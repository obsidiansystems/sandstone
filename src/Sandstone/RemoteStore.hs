{-# Language NamedFieldPuns #-}
-- | Store operations over the Nix daemon protocol.
--
-- Builds with the @builder-rpc-v0@ system feature get a restricted
-- daemon socket via @NIX_REMOTE@. The daemon scans references when
-- store objects are added, and outputs are registered explicitly
-- rather than left behind for Nix to pick up on exit.
--
-- Outside a build there is no scanning and no output submission, so
-- 'declaredStoreOps' states references explicitly and
-- 'realiseDerivation' asks the daemon to build.
module Sandstone.RemoteStore
  ( BuilderRpcM
  , runBuilderRpc
  , runStoreRpc
  , builderSocketPath
  , remoteStoreOps
  , declaredStoreOps
  , registerOutput
  , realiseDerivation
  , storeDir
  ) where

import Control.Exception (bracket)
import Control.Monad (filterM, unless)
import Control.Monad.Except (MonadError, throwError)
import Control.Monad.IO.Class (MonadIO)
import Crypto.Hash qualified
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Default
import Data.Dependent.Sum (DSum (..))
import Data.Foldable (toList)
import Data.HashSet (HashSet)
import Data.HashSet qualified as HashSet
import Data.List qualified as List
import Data.Map qualified as Map
import Data.Map.Monoidal (getMonoidalMap)
import Data.Text qualified as T
import Data.These (These (..), fromThese)
import Data.Set qualified as Set
import Data.Some
import Data.Text (Text)
import Data.Text.Encoding qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Builder qualified as TLB
import Network.Socket qualified as S
import System.Environment (getEnv)
import System.Nix.Build (BuildMode(..))
import System.Nix.ContentAddress
import System.Nix.Derivation
import System.Nix.Derivation.ATerm qualified as ATerm
import System.Nix.Derivation.Traditional
import System.Nix.DerivedPath
import System.Nix.Hash
import System.Nix.Nar qualified as Nar
import System.Nix.OutputName
import System.Nix.StorePath
import System.Nix.StorePath.ContentAddressed (References (..), makeFixedOutputPath)
import System.Nix.Store.Remote
import System.Nix.Store.Remote.MonadStore (RemoteStoreError(..))

import Sandstone.WriteDerivation (StoreOperations(..))

storeDir :: StoreDir
storeDir = def

-- | 'RemoteStoreT' has no 'MonadFail', which the derivation writer
-- needs, so this routes pattern-match failures through
-- 'RemoteStoreError'.
newtype BuilderRpcM a = BuilderRpcM (RemoteStoreT IO a)
  deriving newtype
    ( Functor
    , Applicative
    , Monad
    , MonadIO
    , MonadError RemoteStoreError
    , MonadRemoteStore
    )

instance MonadFail BuilderRpcM where
  fail = throwError . RemoteStoreError_Fixme

-- | The daemon socket a @builder-rpc-v0@ builder is given.
builderSocketPath :: IO FilePath
builderSocketPath = do
  remote <- getEnv "NIX_REMOTE"
  case List.stripPrefix "unix://" remote of
    Just p -> pure p
    Nothing -> fail $ "NIX_REMOTE is not a unix:// daemon socket: " <> remote

-- | Connect to the builder's daemon socket and run an action against
-- it, with the protocol profile pinned to 'builderRpcV0' ahead of the
-- handshake so that 'submitOutput' and 'addToStoreScanning' are
-- negotiated.
runBuilderRpc :: FilePath -> BuilderRpcM a -> IO (Either RemoteStoreError a)
runBuilderRpc = runRpcWith $ setProtoVersion builderRpcV0

-- | Connect to an ordinary daemon socket with the default protocol
-- profile.
runStoreRpc :: FilePath -> BuilderRpcM a -> IO (Either RemoteStoreError a)
runStoreRpc = runRpcWith $ pure ()

runRpcWith :: RemoteStoreT IO () -> FilePath -> BuilderRpcM a -> IO (Either RemoteStoreError a)
runRpcWith beforeGreeting socketPath (BuilderRpcM action) =
  bracket open S.close $ \sock ->
    fmap fst $ runRemoteStoreT sock $ do
      beforeGreeting
      _ <- greetServer
      action
  where
    open = do
      sock <- S.socket S.AF_UNIX S.Stream S.defaultProtocol
      S.connect sock $ S.SockAddrUnix socketPath
      pure sock

remoteStoreOps :: StoreOperations BuilderRpcM
remoteStoreOps = StoreOperations
  { insertDerivation = \derivationWithoutMentionedInputs -> let drv = withMentionedInputs storeDir derivationWithoutMentionedInputs in
      withValidName (unStorePathName (name drv) <> ".drv") $ \drvName -> do
        sd <- getStoreDir
        aterm <- derivationATerm sd drv
        addedDerivationPath <- addToStoreScanning
          drvName
          -- The daemon reads text and flat adds as raw file contents,
          -- only nar-method adds are NAR-encoded.
          (\yield -> yield $ T.encodeUtf8 aterm)
          ContentAddressMethod_Text
          (Some HashAlgo_SHA256)
        requireInputsAsReferences sd drvName aterm drv addedDerivationPath
        pure addedDerivationPath
  , insertFileFromPath = \fp fileName ->
      withValidName fileName $ \fileName' ->
        addToStoreScanning
          fileName'
          (Nar.dumpPath fp)
          ContentAddressMethod_NixArchive
          (Some HashAlgo_SHA256)
  }

-- | Like 'remoteStoreOps' but with references declared up front, since
-- ordinary daemon connections don't offer the scanning operation.
declaredStoreOps :: StoreOperations BuilderRpcM
declaredStoreOps = StoreOperations
  { insertDerivation = \derivationWithoutMentionedInputs -> let drv = withMentionedInputs storeDir derivationWithoutMentionedInputs in
      withValidName (unStorePathName (name drv) <> ".drv") $ \drvName -> do
        sd <- getStoreDir
        aterm <- derivationATerm sd drv
        addTextToStore
          (StoreText drvName aterm)
          (inputStorePaths drv)
          RepairMode_DontRepair
  , insertFileFromPath = \fp fileName ->
      withValidName fileName $ \fileName' ->
        addToStore
          fileName'
          (Nar.dumpPath fp)
          ContentAddressMethod_NixArchive
          (Some HashAlgo_SHA256)
          mempty
          RepairMode_DontRepair
  }

-- | Declare every store path that the builder, args or env mention as
-- an input. The daemon scans the text for references, but Nix computes
-- the store path from the declared inputs, so an undeclared path makes
-- Nix miss the outputs it built.
withMentionedInputs :: StoreDir -> Derivation -> Derivation
withMentionedInputs sd drv = drv
  { inputs = inputs drv <> foldMap (derivationInputsFromSingleDerivedPath . SingleDerivedPath_Opaque) mentioned }
  where
    storePrefix = T.decodeUtf8 (unStoreDir sd) <> "/"
    isBaseNameCharacter character =
      isAsciiLower character || isAsciiUpper character || isDigit character || character `elem` ("+-._?=" :: String)
    -- A fixed-output derivation names its own output in the variable
    -- of that output, which is not an input.
    ownOutputs = case outputs drv of
      _ :=> byName -> Set.map outputNameToText (Map.keysSet byName)
    texts =
      builder drv
        : toList (args drv)
        <> [value | (variable, value) <- Map.toList (env drv), variable `Set.notMember` ownOutputs]
    mentioned =
      [ path
      | text <- texts
      , afterPrefix <- drop 1 (T.splitOn storePrefix text)
      , Right path <- [parsePathFromText sd (storePrefix <> T.takeWhile isBaseNameCharacter afterPrefix)]
      ]

-- | Fail when the daemon's scan gave the derivation other references
-- than its inputs. Nix computes the path from the inputs, so it wouldn't
-- find the derivation's outputs.
requireInputsAsReferences :: StoreDir -> StorePathName -> Text -> Derivation -> StorePath -> BuilderRpcM ()
requireInputsAsReferences sd drvName aterm drv addedDerivationPath =
  unless (addedDerivationPath == pathFromInputs) $ do
    -- The restricted store reports the paths that this builder can't
    -- see as not valid.
    unseenInputs <- filterM (fmap not . isValidPath) (HashSet.toList inputPaths)
    fail $ "the daemon gave " <> rendered addedDerivationPath
      <> " other references than its inputs, so Nix would look for its outputs under "
      <> rendered pathFromInputs
      <> ". Inputs that this builder can't see: "
      <> (if null unseenInputs then "none" else unwords (List.sort (map rendered unseenInputs)))
  where
    rendered = T.unpack . storePathToText sd
    inputPaths = inputStorePaths drv
    pathFromInputs =
      makeFixedOutputPath sd ContentAddressMethod_Text
        (HashAlgo_SHA256 :=> Crypto.Hash.hash (T.encodeUtf8 aterm))
        (References inputPaths False)
        drvName

withValidName
  :: Applicative m
  => Text
  -> (StorePathName -> m StorePath)
  -> m (Either InvalidPathError StorePath)
withValidName n k = case mkStorePathName n of
  Left e -> pure $ Left $ PathNameInvalid e
  Right n' -> Right <$> k n'

inputStorePaths :: Derivation -> HashSet StorePath
inputStorePaths = foldMap (HashSet.singleton . rootPath) . derivationInputsToDerivedPaths . inputs
  where
    rootPath = \case
      SingleDerivedPath_Opaque p -> p
      SingleDerivedPath_Built s _ -> rootPath s

-- | Register an already-added store object as an output of the
-- currently running derivation.
registerOutput :: StorePath -> OutputName -> BuilderRpcM ()
registerOutput path = submitOutput (SingleDerivedPath_Opaque path)

-- | Ask the daemon to build all outputs of a derivation.
realiseDerivation :: StorePath -> BuilderRpcM ()
realiseDerivation drv =
  buildPaths
    (Set.singleton $ DerivedPath_Built (SingleDerivedPath_Opaque drv) OutputsSpec_All)
    BuildMode_Normal

-- | Uses the @xp-dyn-drv@ format version when an input is an output of
-- a dynamic derivation.
derivationATerm :: Applicative m => StoreDir -> Derivation -> m Text
derivationATerm sd drv = pure $ withVersion $ TL.toStrict $ TLB.toLazyText $
  ATerm.buildTraditionalDerivationWith
    inputsBuilder
    (\_ -> ATerm.buildFreeformDerivationOutput sd)
    (withoutName drv{ outputs = fromSpecificOutputs sd (name drv) (outputs drv) })
  where
    -- Nix rejects inputs that are not in the order of their store
    -- paths as text, which is not the order of 'StorePath' in every
    -- version of hnix-store.
    inStorePathOrder = List.sortOn (storePathToText sd)
    drvInputs = List.sortOn (storePathToText sd . fst) $ Map.toList $ getMonoidalMap $ unDerivedPathMap $ drvs $ inputs drv

    isDynamic (ChildNode node) = case node of
      This _ -> False
      _ -> True

    withVersion aterm
      | any (isDynamic . snd) drvInputs
      , Just rest <- T.stripPrefix "Derive(" aterm = "DrvWithVersion(\"xp-dyn-drv\"," <> rest
      | otherwise = aterm

    inputsBuilder _ =
      listOf (\(drvPath, node) -> "(" <> quoted (storePathToText sd drvPath) <> "," <> nodeBuilder node <> ")") drvInputs
        <> ","
        <> listOf (quoted . storePathToText sd) (inStorePathOrder $ Set.toList $ srcs $ inputs drv)

    nodeBuilder (ChildNode node) =
      let (outputNames, children) = fromThese mempty mempty node
          outputNamesBuilder = listOf (quoted . outputNameToText) (Set.toList outputNames)
      in if null children
        then outputNamesBuilder
        else "(" <> outputNamesBuilder <> ","
          <> listOf
              (\(outputName, child) -> "(" <> quoted (outputNameToText outputName) <> "," <> nodeBuilder child <> ")")
              (Map.toList $ getMonoidalMap children)
          <> ")"

    listOf _ [] = "[]"
    listOf element (first : rest) = "[" <> element first <> foldMap (\next -> "," <> element next) rest <> "]"

    -- Store paths and output names do not contain characters that
    -- ATerm escapes.
    quoted text = "\"" <> TLB.fromText text <> "\""
