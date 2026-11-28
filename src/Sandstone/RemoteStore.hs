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

import Control.Monad.Except (MonadError, throwError)
import Control.Monad.IO.Class (MonadIO)
import Data.Default
import Data.HashSet (HashSet)
import Data.HashSet qualified as HashSet
import Data.List qualified as List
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
import System.Nix.StringContext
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
  { insertDerivation = insertDerivationWithInputsAsReferences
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
  { insertDerivation = insertDerivationWithInputsAsReferences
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

-- | The derivation with the inputs of its context. A derivation with
-- its whole closure as context would need the store to list that
-- closure, and no derivation here refers to one.
derivationWithInputs :: MonadFail m => ContextDerivation DerivationOutputs -> m Derivation
derivationWithInputs contextDerivation =
  case derivationFromContext contextDerivation of
    (drv, closureDerivations)
      | Set.null closureDerivations -> pure drv
      | otherwise -> fail $ "the derivation " <> show (contextDerivationName contextDerivation)
          <> " refers to the whole closure of " <> show closureDerivations
          <> ", whose inputs this store doesn't compute"

-- | Nix computes a derivation's path from its inputs, so they are its
-- references.
insertDerivationWithInputsAsReferences :: ContextDerivation DerivationOutputs -> BuilderRpcM (Either InvalidPathError StorePath)
insertDerivationWithInputsAsReferences contextDerivation = do
  drv <- derivationWithInputs contextDerivation
  withValidName (unStorePathName (name drv) <> ".drv") $ \drvName -> do
    sd <- getStoreDir
    let aterm = derivationATerm sd drv
    requireMentionedPathsAsInputs sd drvName aterm drv
    addToStore
      drvName
      -- The daemon reads text and flat adds as raw file contents, only
      -- nar-method adds are NAR-encoded.
      (\yield -> yield $ T.encodeUtf8 aterm)
      ContentAddressMethod_Text
      (Some HashAlgo_SHA256)
      (Set.fromList (HashSet.toList (inputStorePaths drv)))
      RepairMode_DontRepair

-- | Fail when the derivation names a store path that isn't an input or one
-- of its outputs, since Nix wouldn't put it in the sandbox and the garbage
-- collector could delete it.
requireMentionedPathsAsInputs :: MonadFail m => StoreDir -> StorePathName -> Text -> Derivation -> m ()
requireMentionedPathsAsInputs sd drvName aterm drv =
  case HashSet.toList (hashPartsIn aterm `HashSet.difference` knownHashParts) of
    [] -> pure ()
    unknownHashParts -> fail $ "the derivation " <> T.unpack (unStorePathName drvName)
      <> " names store paths that aren't among its inputs: "
      <> unwords (List.sort [T.unpack storePrefix <> T.unpack hashPart <> "-..." | hashPart <- unknownHashParts])
  where
    storePrefix = T.decodeUtf8 (unStoreDir sd) <> "/"
    -- The outputs come first in the ATerm, before the input derivations.
    (outputsPart, _) = T.breakOn "],[" aterm
    knownHashParts = hashPartsIn (T.unwords (map (storePathToText sd) (HashSet.toList (inputStorePaths drv)))) <> hashPartsIn outputsPart
    hashPartsIn text = HashSet.fromList
      [ hashPart
      | afterPrefix <- drop 1 (T.splitOn storePrefix text)
      , let (hashPart, afterHash) = T.splitAt 32 afterPrefix
      , T.length hashPart == 32
      , "-" `T.isPrefixOf` afterHash
      , T.all (`elem` ("0123456789abcdfghijklmnpqrsvwxyz" :: String)) hashPart
      ]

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
