{-# Language NamedFieldPuns #-}
-- | Write one compile derivation per module for a set of modules that
-- are compiled with the same @ghc@ flags, such as the modules of one
-- library or executable, and one per non-Haskell source, such as a C
-- file, that @ghc@ compiles.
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
  , writeModuleDerivations
  , writeModuleTreeDerivation
  , SourceCompileCall (..)
  , writeSourceDerivation
  , writeSourceObjectTreeDerivation
  , storeNameify
  , shellQuote
  ) where

import Prelude hiding (log)

import Control.Monad.Trans.State
import Control.Monad.Trans.Class
import Data.Char (isAlphaNum, isAscii)
import Data.Graph
import Data.Map (Map)
import Data.Map qualified as Map
import Data.List.NonEmpty qualified as NEL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import System.FilePath (takeExtension, takeFileName)
import System.Nix.DerivedPath
import System.Nix.Derivation
import System.Nix.JSON ()
import System.Nix.Placeholder
import System.Nix.StorePath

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
  -- | Whether Nix asks substituters for the outputs of the compile
  -- and module tree derivations. Turn it off when no substituter has
  -- them: Nix sends every substituter a request for every derivation.
  , allowSubstitutes :: Bool
  } deriving (Eq, Ord, Show)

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
      (storeNameify $ dottedName <> T.pack (takeExtension (sourcePath module')))

    Just dependencyDrvs <- pure $ traverse (flip Map.lookup memo) dependencies

    let rendered = pathOrPlaceholderFromSingleDerivedPath storeDir
    let ghc = rendered (ghcPath options)
    let bash = rendered (bashPath options)
    let coreutils = rendered (coreutilsPath options)
    let lndir = rendered (lndirPath options)

    let interfaceOf = flip SingleDerivedPath_Built interface . SingleDerivedPath_Opaque
    let relativeSource = T.pack (sourcePath module')
    -- A module's name, and so its path, can have an apostrophe.
    let modulePath ext = T.pack (pathNoExt module') <> "." <> ext
    let built ext = shellQuote (outputDirectory options <> "/" <> modulePath ext)
    let objectOutput ext = "\"$object\"/" <> shellQuote (modulePath ext)
    let interfaceOutput ext = "\"$interface\"/" <> shellQuote (modulePath ext)
    -- ghc -M ignores the suffix flags, so the module graph names o and hi
    -- files whatever the flags say.
    let flagSuffix flag defaultSuffix =
          (if hsBoot module' then (<> "-boot") else id) $
            last (defaultSuffix : [suffix | (given, suffix) <- zip (ghcFlags options) (drop 1 (ghcFlags options)), given == flag])
    let objectExtension = flagSuffix "-osuf" "o"
    let interfaceExtension = flagSuffix "-hisuf" "hi"
    let dynamicObjectExtension = flagSuffix "-dynosuf" "dyn_o"
    let dynamicInterfaceExtension = flagSuffix "-dynhisuf" "dyn_hi"
    let dynamicToo = "-dynamic-too" `elem` ghcFlags options

    Right drvPath <- insertDerivation ops $ Derivation
      { name = bad $ storeNameify $ "compile-" <> dottedName
      , outputs = outputsFromList [object, interface]
      , inputs = foldMap
          derivationInputsFromSingleDerivedPath
          $ SingleDerivedPath_Opaque source
          : ghcPath options
          : bashPath options
          : coreutilsPath options
          : lndirPath options
          : flagInputs options
          <> toolPaths options
          <> (contents <$> entries)
          <> dependencyObjects
          <> (interfaceOf <$> dependencyDrvs)
          <> (interfaceOf . compileDerivation <$> externals)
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
            -- the interface output to link into it, so the script does not grow
            -- with the number of interfaces.
            [ "while [ $# -gt 0 ]; do mkdir -p \"$1\"; " <> lndir <> "/bin/lndir -silent \"$2\" \"$1\"; shift 2; done"
            ]
            <>
            concatMap (copyEntryCommands storeDir) entries
            <>
            [ "mkdir -p \"$(dirname " <> shellQuote relativeSource <> ")\""
            , "cp " <> storePathToText storeDir source <> " " <> shellQuote relativeSource
            , T.unwords $ [ghc <> "/bin/ghc", "-c", shellQuote relativeSource] <> (shellQuote <$> ghcFlags options)
            , "mkdir -p \"$(dirname " <> objectOutput objectExtension <> ")\" \"$(dirname " <> interfaceOutput interfaceExtension <> ")\""
            , "cp " <> built objectExtension <> " " <> objectOutput objectExtension
            , "cp " <> built interfaceExtension <> " " <> interfaceOutput interfaceExtension
            ]
            <>
            (if dynamicToo
              then
                [ "cp " <> built dynamicObjectExtension <> " " <> objectOutput dynamicObjectExtension
                , "cp " <> built dynamicInterfaceExtension <> " " <> interfaceOutput dynamicInterfaceExtension
                ]
              else [])
          , "compile"
          ]
          <> V.fromList
            ( concat
                [ [outputDirectory options, rendered (interfaceOf dependencyDrv)]
                | dependencyDrv <- dependencyDrvs
                ]
                <> concat [[outputDirectory options, rendered dependencyObject] | dependencyObject <- dependencyObjects]
                <> concat
                  [ [interfaceDirectory external, rendered (interfaceOf (compileDerivation external))]
                  | external <- externals
                  ]
            )
      , env = Map.fromList $
          [ ("object", renderPlaceholder $ createPlaceholder object)
          , ("interface", renderPlaceholder $ createPlaceholder interface)
          , ("PATH", T.intercalate ":" (map (<> "/bin") (coreutils : map rendered (toolPaths options))))
          -- ghc encodes file names in the locale's encoding, and a
          -- module's name can have letters outside ASCII.
          , ("LANG", "C.UTF-8")
          ]
          <> substitutesEnvironment options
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
      , env = Map.fromList $
          [ ("out", renderPlaceholder $ createPlaceholder out)
          , ("PATH", coreutils <> "/bin")
          ]
          <> substitutesEnvironment options
      }
    pure drvPath

-- | One @ghc@ call that compiles a non-Haskell source, such as a C file,
-- in one way.
data SourceCompileCall = SourceCompileCall
  { sourceCompileArguments :: [Text]
  -- ^ All of @ghc@'s arguments, the source file's included.
  , sourceCompileObjectFile :: Text
  -- ^ The object file that the call writes, relative to the working
  -- directory.
  } deriving (Eq, Ord, Show)

-- | Write the derivation that compiles one non-Haskell source, such as a
-- C, C++, assembly or C-- file, with one @ghc@ call per way. Its @object@
-- output has the objects at their paths in the working directory. Each
-- call has all of its flags, so the options' 'ghcFlags' and
-- 'outputDirectory' don't apply.
writeSourceDerivation
  :: MonadFail m
  => StoreDir
  -> StoreOperations m
  -> CompileOptions
  -> FilePath
  -- ^ The directory that the source path is relative to.
  -> FilePath
  -- ^ The source file, which goes to the same relative path in the
  -- working directory.
  -> [SourceCompileCall]
  -> m StorePath
writeSourceDerivation storeDir ops options sourceRoot sourcePath calls = do
    let rendered = pathOrPlaceholderFromSingleDerivedPath storeDir
        ghc = rendered (ghcPath options)
        bash = rendered (bashPath options)
        coreutils = rendered (coreutilsPath options)
        relativeSource = T.pack sourcePath
        entries = workingDirectoryEntries options
        compileCommands call =
          let objectFile = shellQuote (sourceCompileObjectFile call)
              objectOutput = "\"$object\"/" <> objectFile
          in
            [ "mkdir -p \"$(dirname " <> objectFile <> ")\""
            , T.unwords $ (ghc <> "/bin/ghc") : map shellQuote (sourceCompileArguments call)
            , "mkdir -p \"$(dirname " <> objectOutput <> ")\""
            , "cp " <> objectFile <> " " <> objectOutput
            ]

    Right source <- insertFileFromPath ops
      (sourceRoot <> "/" <> sourcePath)
      (storeNameify (T.pack (takeFileName sourcePath)))

    Right drvPath <- insertDerivation ops $ Derivation
      { name = bad $ storeNameify $ "compile-" <> relativeSource
      , outputs = outputsFromList [object]
      , inputs = foldMap
          derivationInputsFromSingleDerivedPath
          $ SingleDerivedPath_Opaque source
          : ghcPath options
          : bashPath options
          : coreutilsPath options
          : flagInputs options
          <> toolPaths options
          <> (contents <$> entries)
      , platform = buildPlatform options
      , builder = bash <> "/bin/bash"
      , args = V.fromList
          [ "-c"
          , T.intercalate ";" $
            [ "set -eu"
            , "mkdir -p " <> shellQuote (workingDirectory options)
            , "cd " <> shellQuote (workingDirectory options)
            ]
            <> concatMap (copyEntryCommands storeDir) entries
            <>
            [ "mkdir -p \"$(dirname " <> shellQuote relativeSource <> ")\""
            , "cp --no-preserve=mode " <> storePathToText storeDir source <> " " <> shellQuote relativeSource
            ]
            <> concatMap compileCommands calls
          , "compile"
          ]
      , env = Map.fromList $
          [ ("object", renderPlaceholder $ createPlaceholder object)
          , ("PATH", T.intercalate ":" (map (<> "/bin") (coreutils : map rendered (toolPaths options))))
          , ("LANG", "C.UTF-8")
          ]
          <> substitutesEnvironment options
      }
    pure drvPath

-- | Write a derivation that copies the @object@ outputs of the given
-- source derivations into one directory tree. It gets the outputs as
-- arguments, not in its script, so that a unit with thousands of sources
-- doesn't make the script longer than one argument may be.
writeSourceObjectTreeDerivation
  :: MonadFail m
  => StoreDir
  -> StoreOperations m
  -> CompileOptions
  -> StorePathName
  -> [StorePath]
  -> m StorePath
writeSourceObjectTreeDerivation storeDir ops options treeName sourceDrvs = do
    let rendered = pathOrPlaceholderFromSingleDerivedPath storeDir
        bash = rendered (bashPath options)
        coreutils = rendered (coreutilsPath options)
        objects = [SingleDerivedPath_Built (SingleDerivedPath_Opaque sourceDrv) object | sourceDrv <- sourceDrvs]

    Right drvPath <- insertDerivation ops $ Derivation
      { name = treeName
      , outputs = outputsFromList [out]
      , inputs = foldMap
          derivationInputsFromSingleDerivedPath
          $ bashPath options
          : coreutilsPath options
          : objects
      , platform = buildPlatform options
      , builder = bash <> "/bin/bash"
      , args = V.fromList $
          [ "-c"
          , "set -eu; mkdir -p \"$out\"; for objects in \"$@\"; do cp -r --no-preserve=mode \"$objects\"/. \"$out\"/; done"
          , "collect"
          ]
          <> map rendered objects
      , env = Map.fromList $
          [ ("out", renderPlaceholder $ createPlaceholder out)
          , ("PATH", coreutils <> "/bin")
          ]
          <> substitutesEnvironment options
      }
    pure drvPath

copyEntryCommands :: StoreDir -> WorkingDirectoryEntry -> [Text]
copyEntryCommands storeDir entry =
  [ "mkdir -p \"$(dirname " <> shellQuote (relativePath entry) <> ")\""
  , "cp -rT --no-preserve=mode "
      <> pathOrPlaceholderFromSingleDerivedPath storeDir (contents entry)
      <> (if T.null (contentsSubpath entry) then "" else "/" <> shellQuote (contentsSubpath entry))
      <> " "
      <> shellQuote (relativePath entry)
  ]

-- | Nix's @derivation@ writes @allowSubstitutes = false@ as the empty
-- string.
substitutesEnvironment :: CompileOptions -> [(Text, Text)]
substitutesEnvironment options
  | allowSubstitutes options = []
  | otherwise = [("allowSubstitutes", "")]

-- | A store path name for a module or file name. Such a name can have
-- characters that a store path name cannot, like an apostrophe or a
-- letter outside ASCII, and it can start with a dot.
storeNameify :: Text -> Text
storeNameify text = case T.uncons replaced of
  Just ('.', rest) -> T.cons '_' rest
  Just _ -> replaced
  Nothing -> "_"
  where
    replaced = T.map (\c -> if isAscii c && isAlphaNum c || c `elem` ("+-._?=" :: String) then c else '-') text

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
