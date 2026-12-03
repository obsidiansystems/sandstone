{-# Language NamedFieldPuns #-}
module Sandstone.WriteDerivation where

import Prelude hiding (log)

import Control.Monad.Trans.State
import Control.Monad.Trans.Class
import Data.Dependent.Sum
import Data.Graph
import Data.List (intersperse)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Some
import Data.List.NonEmpty qualified as NEL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import System.Nix.ContentAddress
import System.Nix.DerivedPath
import System.Nix.Derivation
import System.Nix.JSON ()
import System.Nix.Hash
import System.Nix.OutputName
import System.Nix.Placeholder
import System.Nix.StorePath

import Sandstone.GhcMakefile.Graph
import Sandstone.StringContext

type DrvMemo = Map Module StorePath

-- | Adding derivations and files to the store. A derivation gets its
-- inputs from the context of its text.
data StoreOperations m = StoreOperations
  { insertDerivation :: ContextDerivation DerivationOutputs -> m (Either InvalidPathError StorePath)
  , insertFileFromPath :: FilePath -> Text -> m (Either InvalidPathError StorePath)
    -- | A directory with only the listed files, relative to it, as copies
    -- of those files would give it: symlinks are followed.
  , insertDirectoryWithListedFiles :: FilePath -> [FilePath] -> Text -> m (Either InvalidPathError StorePath)
  }

data PathCtx = PathCtx
  { ghcPath :: SingleDerivedPath
  , bashPath :: SingleDerivedPath
  , coreutilsPath :: SingleDerivedPath
  , lndirPath :: SingleDerivedPath
  } deriving (Eq, Ord, Show)

writeBothDerivations
  :: MonadFail m
  => (Text -> m ())
  -> StoreDir
  -> StoreOperations m
  -> PathCtx
  -> FilePath
  -> Graph
  -> (Vertex -> (Module, b, [Module]))
  -> m StorePath
writeBothDerivations log storeDir ops ctx sourceRoot graph lookupVertex = do
  let todo = fmap ((\(a, _, b) -> (a, b)) . lookupVertex) $ reverseTopSort graph
  memo <- flip execStateT Map.empty $ mapM_ (uncurry $ writeCompilationDerivation' log storeDir ops ctx sourceRoot) todo
  writeLinkDerivation log storeDir ops ctx memo $ (\(a, _, _) -> a) . lookupVertex <$> vertices graph

writeCompilationDerivation'
  :: MonadFail m
  => (Text -> m ())
  -> StoreDir
  -> StoreOperations m
  -> PathCtx
  -> FilePath
  -> Module
  -> [Module]
  -> StateT DrvMemo m ()
writeCompilationDerivation' log storeDir ops ctx sourceRoot node deps = do
  memo <- get
  drvPath <- lift $ writeCompilationDerivation log storeDir ops ctx sourceRoot memo node deps
  modify $ Map.insert node drvPath

out, interface, object :: OutputName
out = OutputName $ bad "out"
object = OutputName $ bad "object"
interface = OutputName $ bad "interface"

writeCompilationDerivation
  :: forall m
  .  MonadFail m
  => (Text -> m ())
  -> StoreDir
  -> StoreOperations m
  -> PathCtx
  -> FilePath
  -> DrvMemo
  -> Module
  -> [Module]
  -> m StorePath
writeCompilationDerivation log storeDir ops ctx sourceRoot memo module' deps = do
    let print' :: Show a => a -> m ()
        print' = log . T.pack . show

    print' module'

    Right source <- insertFileFromPath ops
      (sourceRoot <> "/" <> pathNoExt module' <> "." <> T.unpack (sourceExt module'))
      (T.intercalate "." (NEL.toList $ moduleName module') <> "." <> sourceExt module')
    print' source

    log "==> CTX:"
    print' ctx
    log "CTX <=="

    Just deps' <- pure $ traverse (flip Map.lookup memo) deps
    log "==> DEPS:"
    print' deps'
    log "DEPS <=="


    let pathText = derivedPathText storeDir
    let ghc = pathText (ghcPath ctx)
    let bash = pathText (bashPath ctx)
    let coreutils = pathText (coreutilsPath ctx)
    let lndir = pathText (lndirPath ctx)
    let interfaceOf drvPath = SingleDerivedPath_Built (SingleDerivedPath_Opaque drvPath) interface

    Right result2 <- insertDerivation ops $ ContextDerivation
      { contextDerivationName = bad $ "compile-" <> T.intercalate "." (NEL.toList $ moduleName module')
      , contextDerivationOutputs = outputsFromList [object, interface]
      , contextDerivationPlatform = "x86_64-linux"
      , contextDerivationBuilder = bash <> "/bin/bash"
      , contextDerivationArgs = let
         objectPath = textWithoutContext $ "$object/" <> T.intercalate "/" (NEL.toList $ moduleName module') <> "." <> objectExt module'
         interfacePath = textWithoutContext $ "$interface/" <> T.intercalate "/" (NEL.toList $ moduleName module') <> "." <> interfaceExt module'
        in V.fromList
          [ "-c"
          , bashBuilderScript $
            [ "set -xeu"
            , "echo $PATH"
            , "mkdir -p $(dirname " <> objectPath <> ")"
            , "mkdir -p $(dirname " <> interfacePath <> ")"
            ]
            <>
            fmap
              (\d -> intercalateContext " "
                [ lndir <> "/bin/lndir"
                , pathText (interfaceOf d)
                , "$interface"
                ])
              deps'
            <>
            [ intercalateContext " " $
              [ ghc <> "/bin/ghc"
              , "-c"
              , storePathText storeDir source
              , "-o", objectPath
              , "-ohi", interfacePath
              , "-hidir $interface"
              ]
            ]
          ]
      , contextDerivationEnv = Map.fromList
          [ ("object", textWithoutContext $ renderPlaceholder $ createPlaceholder object)
          , ("interface", textWithoutContext $ renderPlaceholder $ createPlaceholder interface)
          , ("PATH", coreutils <> "/bin")
          ]
      }
    print' result2
    pure result2

writeLinkDerivation
  :: forall m
  .  MonadFail m
  => (Text -> m ())
  -> StoreDir
  -> StoreOperations m
  -> PathCtx
  -> DrvMemo
  -> [Module]
  -> m StorePath
writeLinkDerivation log storeDir ops ctx memo deps = do
    let print' :: Show a => a -> m ()
        print' = log . T.pack . show

    log "==> CTX:"
    print' ctx
    log "CTX <=="

    Just deps' <- pure $ traverse (flip Map.lookup memo) deps
    log "==> DEPS:"
    print' deps'
    log "DEPS <=="


    let pathText = derivedPathText storeDir
    let ghc = pathText (ghcPath ctx)
    let bash = pathText (bashPath ctx)
    let coreutils = pathText (coreutilsPath ctx)

    Right result2 <- insertDerivation ops $ ContextDerivation
      { contextDerivationName = bad $ "link"
      , contextDerivationOutputs = outputsFromList [out]
      , contextDerivationPlatform = "x86_64-linux"
      , contextDerivationBuilder = bash <> "/bin/bash"
      , contextDerivationArgs = V.fromList
          [ "-c"
          , bashBuilderScript $
            [ "set -xeu"
            , "echo $PATH"
            , intercalateContext " " $
              [ ghc <> "/bin/ghc"
              , "-o", "$out"
              ]
              <> [ pathText (SingleDerivedPath_Built (SingleDerivedPath_Opaque d) object)
                     <> textWithoutContext ("/" <> T.intercalate "/" (NEL.toList $ moduleName dep) <> "." <> objectExt dep)
                 | dep <- deps
                 -- Skip .o-boot files, which are empty
                 , not $ hsBoot dep
                 , Just d <- pure $ Map.lookup dep memo
                 ]
            ]
          ]
      , contextDerivationEnv = Map.fromList
          [ ("out", textWithoutContext $ renderPlaceholder $ createPlaceholder out)
          , ("PATH", coreutils <> "/bin")
          ]
      }
    print' result2
    pure result2

caOutputSpec :: ContentAddressedDerivationOutput
caOutputSpec = ContentAddressedDerivationOutput
  { caMethod = ContentAddressMethod_NixArchive
  , caHashAlgo = Some HashAlgo_SHA256
  }

outputsFromList :: [OutputName] -> DSum DerivationType (Map OutputName)
outputsFromList outputs = DerivationType_ContentAddressing :=> (Map.fromList $ (\on -> (on, caOutputSpec)) <$> outputs)

bad :: Text -> StorePathName
bad = either (error . show) id . mkStorePathName

-- | 'T.intercalate' for text with context
intercalateContext :: ContextText -> [ContextText] -> ContextText
intercalateContext separator = mconcat . intersperse separator

-- | Joins a @bash -c@ builder's commands and ends them with @true@, so that
-- bash doesn't exec the last one: an exec'd coreutils program closes the
-- log before it exits, and Nix kills a builder whose log has ended.
bashBuilderScript :: [ContextText] -> ContextText
bashBuilderScript commands = intercalateContext ";" (commands <> ["true"])
