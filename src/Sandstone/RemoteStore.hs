{-# Language LambdaCase #-}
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
  , builderStoreConnection
  , daemonConnection
  , remoteStoreOps
  , declaredStoreOps
  , registerOutput
  , realiseDerivation
  , storeDir
  ) where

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
import Data.Text qualified as T
import Data.Set qualified as Set
import Data.Some
import Data.Text (Text)
import Data.Text.Encoding qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Builder qualified as TLB
import System.Environment (lookupEnv)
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

-- | The daemon socket that a @builder-rpc-v0@ builder gets in
-- @NIX_REMOTE@.
builderStoreConnection :: IO StoreConnection
builderStoreConnection =
  lookupEnv "NIX_REMOTE" >>= \case
    Nothing -> fail "NIX_REMOTE isn't set, so the derivation doesn't have the builder-rpc-v0 system feature"
    Just _ -> storeConnectionFromEnvironment >>= either fail pure

-- | The daemon socket at the given path, or else the daemon that
-- @NIX_REMOTE@ names.
daemonConnection :: Maybe FilePath -> IO StoreConnection
daemonConnection =
  maybe
    (storeConnectionFromEnvironment >>= either fail pure)
    (pure . StoreConnection_Socket . StoreSocketPath)

-- | Connect to the builder's daemon socket and run an action against
-- it, with the protocol profile pinned to 'builderRpcV0' ahead of the
-- handshake so that 'submitOutput' and 'addToStoreScanning' are
-- negotiated.
runBuilderRpc :: StoreConnection -> BuilderRpcM a -> IO (Either RemoteStoreError a)
runBuilderRpc connection (BuilderRpcM action) =
  fst <$> runStoreConnectionWithVersion builderRpcV0 connection action

-- | Connect to an ordinary daemon socket with the default protocol
-- profile.
runStoreRpc :: StoreConnection -> BuilderRpcM a -> IO (Either RemoteStoreError a)
runStoreRpc connection (BuilderRpcM action) =
  fst <$> runStoreConnection connection action

remoteStoreOps :: StoreOperations BuilderRpcM
remoteStoreOps = StoreOperations
  { insertDerivation = \derivationWithoutMentionedInputs -> let drv = withMentionedInputs storeDir derivationWithoutMentionedInputs in
      withValidName (unStorePathName (name drv) <> ".drv") $ \drvName -> do
        sd <- getStoreDir
        let aterm = derivationATerm sd drv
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
        let aterm = derivationATerm sd drv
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

derivationATerm :: StoreDir -> Derivation -> Text
derivationATerm sd drv = TL.toStrict $ TLB.toLazyText $
  ATerm.buildDerivation sd (withoutName drv{ outputs = fromSpecificOutputs sd (name drv) (outputs drv) })
