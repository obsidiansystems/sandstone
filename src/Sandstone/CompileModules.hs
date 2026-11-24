{-# Language NamedFieldPuns #-}
-- | Write one compile derivation per module for a set of modules that
-- are compiled with the same @ghc@ flags, such as the modules of one
-- library or executable.
--
-- Each derivation runs @ghc -c@ on one source file in a working
-- directory that the caller describes with 'CompileOptions', so the
-- interfaces and objects are the ones @ghc --make@ would have written
-- there with the same flags.
module Sandstone.CompileModules
  ( CompileOptions (..)
  , WorkingDirectoryEntry (..)
  , ExternalInterface (..)
  , ModuleInputs (..)
  , writeInterfaceNormalizerDerivation
  , writeModuleDerivations
  , writeModuleTreeDerivation
  , abi
  , storeNameify
  , shellQuote
  ) where

import Prelude hiding (log)

import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Trans.State
import Control.Monad.Trans.Class
import Data.Char (isAlphaNum)
import Data.Graph
import Data.Map (Map)
import Data.Map qualified as Map
import Data.List.NonEmpty qualified as NEL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import System.Nix.DerivedPath
import System.Nix.Derivation
import System.Nix.JSON ()
import System.Nix.OutputName
import System.Nix.Placeholder
import System.Nix.StorePath

import Paths_sandstone (getDataFileName)
import Sandstone.GhcMakefile.Graph
import Sandstone.WriteDerivation
  ( StoreOperations(..)
  , DrvMemo
  , out, object, interface
  , outputsFromList
  , bad
  )

-- | A file or directory that every compile derivation copies into its
-- working directory before @ghc@ runs.
data WorkingDirectoryEntry = WorkingDirectoryEntry
  { relativePath :: Text
  , contents :: SingleDerivedPath
  , contentsSubpath :: Text
  -- ^ The file or directory to copy, relative to 'contents'. Empty for
  -- all of it.
  } deriving (Eq, Ord, Show)

-- | What compiling one module needs next to the 'CompileOptions' of
-- its graph.
data ModuleInputs = ModuleInputs
  { externalInterfaces :: [ExternalInterface]
  -- ^ The interfaces from outside the graph that @ghc@ reads.
  , moduleEntries :: [WorkingDirectoryEntry]
  , runsImportedCode :: Bool
  -- ^ Whether compiling the module runs code of the modules that it
  -- imports, as a Template Haskell splice does. It then gets their
  -- objects too.
  } deriving (Eq, Ord, Show)

-- | The interface of a module that another call of
-- 'writeModuleDerivations' compiled, such as a module of another
-- package.
data ExternalInterface = ExternalInterface
  { interfaceDirectory :: Text
  -- ^ Where @ghc@ looks for the interface, relative to the working
  -- directory: an import directory of the module's package.
  , compileDerivation :: StorePath
  } deriving (Eq, Ord, Show)

data CompileOptions = CompileOptions
  { ghcPath :: SingleDerivedPath
  , bashPath :: SingleDerivedPath
  , coreutilsPath :: SingleDerivedPath
  , lndirPath :: SingleDerivedPath
  , buildPlatform :: Text
  -- | The flags of every @ghc -c@ call, without source files or
  -- module names.
  , ghcFlags :: [Text]
  -- | The directory that @ghc@ runs in, relative to the build
  -- directory. Flags with absolute paths name files in it.
  , workingDirectory :: Text
  -- | Where the flags make @ghc@ write objects and interfaces,
  -- relative to the working directory, such as @dist/build@.
  , outputDirectory :: Text
  -- | Store objects that the flags name, such as package databases.
  , flagInputs :: [SingleDerivedPath]
  -- | Store objects with a @bin@ directory of programs that @ghc@
  -- runs, such as a preprocessor that a module names with @-pgmF@.
  , toolPaths :: [SingleDerivedPath]
  , workingDirectoryEntries :: [WorkingDirectoryEntry]
  -- | The output of 'writeInterfaceNormalizerDerivation' for 'ghcPath'.
  , interfaceNormalizer :: SingleDerivedPath
  } deriving (Eq, Ord, Show)

-- | The interface without its source and interface hashes, so importing
-- modules aren't recompiled after an edit that doesn't change the
-- compiled module.
abi :: OutputName
abi = OutputName $ bad "abi"

-- | Write the derivation that compiles the program which rewrites an
-- interface for the 'abi' output, with the given @ghc@.
writeInterfaceNormalizerDerivation
  :: (MonadFail m, MonadIO m)
  => StoreDir
  -> StoreOperations m
  -> SingleDerivedPath
  -- ^ @ghc@
  -> SingleDerivedPath
  -- ^ @bash@
  -> SingleDerivedPath
  -- ^ @coreutils@
  -> Text
  -- ^ The platform to build on.
  -> m StorePath
writeInterfaceNormalizerDerivation storeDir ops ghc bash coreutils platform = do
  sourceFile <- liftIO $ getDataFileName "data/NormalizeInterface.hs"
  Right source <- insertFileFromPath ops sourceFile "NormalizeInterface.hs"
  let rendered = pathOrPlaceholderFromSingleDerivedPath storeDir
  Right drvPath <- insertDerivation ops $ Derivation
    { name = bad "normalize-interface"
    , outputs = outputsFromList [out]
    , inputs = foldMap derivationInputsFromSingleDerivedPath
        [SingleDerivedPath_Opaque source, ghc, bash, coreutils]
    , platform = platform
    , builder = rendered bash <> "/bin/bash"
    , args = V.fromList
        [ "-c"
        , T.intercalate ";"
          [ "set -eu"
          , "mkdir -p $out/bin"
          , T.unwords
              [ rendered ghc <> "/bin/ghc"
              , "-package ghc -dynamic"
              , "-outputdir \"$NIX_BUILD_TOP/objects\""
              , "-o $out/bin/normalize-interface"
              , storePathToText storeDir source
              ]
          ]
        ]
    , env = Map.fromList
        [ ("out", renderPlaceholder $ createPlaceholder out)
        , ("PATH", rendered coreutils <> "/bin")
        ]
    }
  pure drvPath

-- | Write the compile derivation of every module in the graph, and
-- return each module's derivation.
writeModuleDerivations
  :: MonadFail m
  => (Text -> m ())
  -> StoreDir
  -> StoreOperations m
  -> CompileOptions
  -> FilePath
  -- ^ The directory that the source paths are relative to.
  -> (Module -> FilePath)
  -- ^ The source file of a module. The compile derivation puts it at
  -- the same relative path in its working directory.
  -> (Module -> ModuleInputs)
  -> Graph
  -> (Vertex -> (Module, b, [Module]))
  -> m DrvMemo
writeModuleDerivations log storeDir ops options sourceRoot sourcePath moduleInputs graph lookupVertex = do
  let moduleOf = (\(a, _, _) -> a) . lookupVertex
  -- GHC demand-loads interfaces beyond the direct imports whenever a
  -- dependency's signatures or unfoldings mention deeper modules, so
  -- every module gets the transitive closure.
  let todo = [ (moduleOf v, [moduleOf w | w <- reachable graph v, w /= v]) | v <- reverseTopSort graph ]
  flip execStateT Map.empty $ mapM_
    (\(module', dependencies) -> do
      memo <- get
      drvPath <- lift $ writeModuleDerivation log storeDir ops options sourceRoot sourcePath (moduleInputs module') memo module' dependencies
      modify $ Map.insert module' drvPath)
    todo

writeModuleDerivation
  :: forall m
  .  MonadFail m
  => (Text -> m ())
  -> StoreDir
  -> StoreOperations m
  -> CompileOptions
  -> FilePath
  -> (Module -> FilePath)
  -> ModuleInputs
  -> DrvMemo
  -> Module
  -> [Module]
  -> m StorePath
writeModuleDerivation log storeDir ops options sourceRoot sourcePath moduleInputs memo module' dependencies = do
    let externals = externalInterfaces moduleInputs
    let entries = workingDirectoryEntries options <> moduleEntries moduleInputs
    let objectOf = flip SingleDerivedPath_Built object . SingleDerivedPath_Opaque
    let dependencyObjects = if runsImportedCode moduleInputs then objectOf <$> dependencyDrvs' else []
          where dependencyDrvs' = [drv | Just drv <- flip Map.lookup memo <$> dependencies]
    let dottedName = T.intercalate "." (NEL.toList $ moduleName module')

    Right source <- insertFileFromPath ops
      (sourceRoot <> "/" <> sourcePath module')
      (storeNameify $ dottedName <> "." <> sourceExt module')

    Just dependencyDrvs <- pure $ traverse (flip Map.lookup memo) dependencies

    let rendered = pathOrPlaceholderFromSingleDerivedPath storeDir
    let ghc = rendered (ghcPath options)
    let bash = rendered (bashPath options)
    let coreutils = rendered (coreutilsPath options)
    let lndir = rendered (lndirPath options)
    let normalizer = rendered (interfaceNormalizer options)

    let abiOf = flip SingleDerivedPath_Built abi . SingleDerivedPath_Opaque
    let relativeSource = T.pack (sourcePath module')
    let built ext = outputDirectory options <> "/" <> T.pack (pathNoExt module') <> "." <> ext
    let objectOutput ext = "$object/" <> T.pack (pathNoExt module') <> "." <> ext
    let interfaceOutput ext = "$interface/" <> T.pack (pathNoExt module') <> "." <> ext
    let abiOutput ext = "$abi/" <> T.pack (pathNoExt module') <> "." <> ext
    let normalize way ext = T.unwords
          [ normalizer <> "/bin/normalize-interface"
          , "\"$(" <> ghc <> "/bin/ghc --print-libdir)\""
          , way
          , built ext
          , abiOutput ext
          ]
    let objectExtension = objectExt module'
    let interfaceExtension = interfaceExt module'
    let dynamicToo = "-dynamic-too" `elem` ghcFlags options

    Right drvPath <- insertDerivation ops $ Derivation
      { name = bad $ storeNameify $ "compile-" <> dottedName
      , outputs = outputsFromList [object, interface, abi]
      , inputs = foldMap
          derivationInputsFromSingleDerivedPath
          $ SingleDerivedPath_Opaque source
          : interfaceNormalizer options
          : ghcPath options
          : bashPath options
          : coreutilsPath options
          : lndirPath options
          : flagInputs options
          <> toolPaths options
          <> (contents <$> entries)
          <> dependencyObjects
          <> (abiOf <$> dependencyDrvs)
          <> (abiOf . compileDerivation <$> externals)
      , platform = buildPlatform options
      , builder = bash <> "/bin/bash"
      , args = V.fromList
          [ "-c"
          , T.intercalate ";" $
            [ "set -eu"
            , "mkdir -p " <> shellQuote (workingDirectory options)
            , "cd " <> shellQuote (workingDirectory options)
            , "mkdir -p " <> shellQuote (outputDirectory options)
            ]
            <>
            -- Each interface is a pair of arguments, its directory and
            -- the abi output to link into it, so the script does not grow
            -- with the number of interfaces.
            [ "while [ $# -gt 0 ]; do mkdir -p \"$1\"; " <> lndir <> "/bin/lndir -silent \"$2\" \"$1\"; shift 2; done"
            ]
            <>
            concatMap
              (\entry ->
                [ "mkdir -p \"$(dirname " <> shellQuote (relativePath entry) <> ")\""
                , "cp -rT --no-preserve=mode "
                    <> rendered (contents entry)
                    <> (if T.null (contentsSubpath entry) then "" else "/" <> shellQuote (contentsSubpath entry))
                    <> " "
                    <> shellQuote (relativePath entry)
                ])
              entries
            <>
            [ "mkdir -p \"$(dirname " <> shellQuote relativeSource <> ")\""
            , "cp " <> storePathToText storeDir source <> " " <> shellQuote relativeSource
            , T.unwords $ [ghc <> "/bin/ghc", "-c", shellQuote relativeSource] <> (shellQuote <$> ghcFlags options)
            , "mkdir -p \"$(dirname " <> objectOutput objectExtension <> ")\" \"$(dirname " <> interfaceOutput interfaceExtension <> ")\" \"$(dirname " <> abiOutput interfaceExtension <> ")\""
            , "cp " <> built objectExtension <> " " <> objectOutput objectExtension
            , "cp " <> built interfaceExtension <> " " <> interfaceOutput interfaceExtension
            , normalize "static" interfaceExtension
            ]
            <>
            (if dynamicToo
              then
                [ "cp " <> built ("dyn_" <> objectExtension) <> " " <> objectOutput ("dyn_" <> objectExtension)
                , "cp " <> built ("dyn_" <> interfaceExtension) <> " " <> interfaceOutput ("dyn_" <> interfaceExtension)
                , normalize "dynamic" ("dyn_" <> interfaceExtension)
                ]
              else [])
          , "compile"
          ]
          <> V.fromList
            ( concat
                [ [outputDirectory options, rendered (abiOf dependencyDrv)]
                | dependencyDrv <- dependencyDrvs
                ]
                <> concat [[outputDirectory options, rendered dependencyObject] | dependencyObject <- dependencyObjects]
                <> concat
                  [ [interfaceDirectory external, rendered (abiOf (compileDerivation external))]
                  | external <- externals
                  ]
            )
      , env = Map.fromList
          [ ("object", renderPlaceholder $ createPlaceholder object)
          , ("interface", renderPlaceholder $ createPlaceholder interface)
          , ("abi", renderPlaceholder $ createPlaceholder abi)
          , ("PATH", T.intercalate ":" (map (<> "/bin") (coreutils : map rendered (toolPaths options))))
          ]
      }
    log $ "compile " <> dottedName <> ": " <> storePathToText storeDir drvPath
    pure drvPath

-- | Write a derivation that collects the objects and interfaces of
-- every module into one directory tree, laid out as in the
-- 'outputDirectory' they were compiled in.
writeModuleTreeDerivation
  :: forall m
  .  MonadFail m
  => StoreDir
  -> StoreOperations m
  -> CompileOptions
  -> StorePathName
  -> DrvMemo
  -> m StorePath
writeModuleTreeDerivation storeDir ops options treeName memo = do
    let moduleDrvs = Map.elems memo
    let rendered = pathOrPlaceholderFromSingleDerivedPath storeDir
    let bash = rendered (bashPath options)
    let coreutils = rendered (coreutilsPath options)
    let builtOutput outputName moduleDrv =
          SingleDerivedPath_Built (SingleDerivedPath_Opaque moduleDrv) outputName

    Right drvPath <- insertDerivation ops $ Derivation
      { name = treeName
      , outputs = outputsFromList [out]
      , inputs = foldMap
          derivationInputsFromSingleDerivedPath
          $ bashPath options
          : coreutilsPath options
          : concatMap (\moduleDrv -> [builtOutput object moduleDrv, builtOutput interface moduleDrv]) moduleDrvs
      , platform = buildPlatform options
      , builder = bash <> "/bin/bash"
      , args = V.fromList
          [ "-c"
          , T.intercalate ";" $
            [ "set -eu"
            , "mkdir -p $out"
            ]
            <>
            concatMap
              (\moduleDrv ->
                [ "cp -r --no-preserve=mode " <> rendered (builtOutput object moduleDrv) <> "/. $out/"
                , "cp -r --no-preserve=mode " <> rendered (builtOutput interface moduleDrv) <> "/. $out/"
                ])
              moduleDrvs
          ]
      , env = Map.fromList
          [ ("out", renderPlaceholder $ createPlaceholder out)
          , ("PATH", coreutils <> "/bin")
          ]
      }
    pure drvPath

-- | A store path name for a module or file name. Such a name can have
-- characters that a store path name cannot, like an apostrophe, and it
-- can start with a dot.
storeNameify :: Text -> Text
storeNameify text = case T.uncons replaced of
  Just ('.', rest) -> T.cons '_' rest
  Just _ -> replaced
  Nothing -> "_"
  where
    replaced = T.map (\c -> if isAlphaNum c || c `elem` ("+-._?=" :: String) then c else '-') text

-- | A word of a @bash -c@ script. A @ghc@ flag can contain spaces and
-- parentheses, as a @-package-id@ argument with a module renaming does.
--
-- Example:
--
--   shellQuote "package-0.1-WMu8HV1Y (Package.A, Package.B.C)"
--   => 'package-0.1-WMu8HV1Y (Package.A, Package.B.C)'
--   shellQuote "Foo'Bar"
--   => 'Foo'\''Bar'
shellQuote :: Text -> Text
shellQuote word = "'" <> T.replace "'" "'\\''" word <> "'"
