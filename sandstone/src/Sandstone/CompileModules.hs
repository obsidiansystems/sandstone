{-# Language NamedFieldPuns #-}
-- | Write one compile derivation per module for a set of modules that
-- are compiled with the same @ghc@ calls, such as the modules of one
-- library or executable, and one per non-Haskell source, such as a C
-- file, that @ghc@ compiles.
--
-- Each derivation runs @ghc -c@ on one source file in a working
-- directory that the caller describes with 'CompileOptions', once per
-- call, so the interfaces and objects are the ones @ghc --make@ would have
-- written there with the same flags.
--
-- A derivation's script doesn't grow with its inputs or flags: it gets
-- those as arguments. Linux limits one argument to 128 KiB, and a unit
-- with hundreds of dependencies or modules would make a script longer
-- than that.
module Sandstone.CompileModules
  ( CompileOptions (..)
  , ModuleCompileCall (..)
  , OutputSuffixes (..)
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
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Function (on)
import Data.Graph
import Data.Map (Map)
import Data.Map qualified as Map
import Data.List.NonEmpty qualified as NEL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import System.FilePath (takeExtension, takeFileName)
import System.Nix.DerivedPath
import System.Nix.JSON ()
import System.Nix.Placeholder
import System.Nix.StorePath

import Sandstone.GhcMakefile.Graph
import Sandstone.StringContext
import Sandstone.WriteDerivation
  ( StoreOperations(..)
  , DrvMemo
  , out, object, interface
  , outputsFromList
  , intercalateContext
  , bashBuilderScript
  )

-- | A directory that every compile derivation links into its working
-- directory before @ghc@ runs.
data WorkingDirectoryEntry = WorkingDirectoryEntry
  { relativePath :: Text
  , contents :: SingleDerivedPath
  , contentsSubpath :: Text
  -- ^ The directory to link, relative to 'contents'. Empty for all of it.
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
  , buildPlatform :: Text
  -- | The @ghc -c@ calls that compile each module, in order.
  , moduleCompileCalls :: [ModuleCompileCall]
  -- | The directory that @ghc@ runs in, relative to the build
  -- directory. Flags with absolute paths name files in it.
  , workingDirectory :: Text
  -- | Where the flags make @ghc@ write objects and interfaces,
  -- relative to the working directory, such as @dist/build@.
  , outputDirectory :: Text
  -- | Store objects that the flags need without naming them, such as
  -- a library whose include directory is in their closure. Each
  -- compile derivation names them in its @flagInputs@ variable.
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

-- | One @ghc -c@ call that compiles a module in one way, or in two with
-- @-dynamic-too@.
data ModuleCompileCall = ModuleCompileCall
  { moduleCompileFlags :: [ContextText]
  -- ^ Without the source file or module names. Their context is the store
  -- objects that they name.
  , moduleCompileOutputs :: [OutputSuffixes]
  -- ^ The object and interface that the call writes for each way.
  } deriving (Eq, Ord, Show)

-- | The suffixes of the object and interface files of one way, such as
-- @p_o@ and @p_hi@ for profiling. A boot module's files have @-boot@
-- appended.
data OutputSuffixes = OutputSuffixes
  { objectSuffix :: Text
  , interfaceSuffix :: Text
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

    let pathText = derivedPathText storeDir
    let ghc = pathText (ghcPath options)
    let bash = pathText (bashPath options)
    let coreutils = pathText (coreutilsPath options)

    let interfaceOf = flip SingleDerivedPath_Built interface . SingleDerivedPath_Opaque
    let relativeSource = T.pack (sourcePath module')
    -- A module's name, and so its path, can have an apostrophe.
    let modulePath ext = T.pack (pathNoExt module') <> "." <> ext
    let built ext = shellQuote (outputDirectory options <> "/" <> modulePath ext)
    let objectOutput ext = "\"$object\"/" <> shellQuote (modulePath ext)
    let interfaceOutput ext = "\"$interface\"/" <> shellQuote (modulePath ext)
    let withBootSuffix = if hsBoot module' then (<> "-boot") else id
    let copyOutputs suffixes =
          let objectExtension = withBootSuffix (objectSuffix suffixes)
              interfaceExtension = withBootSuffix (interfaceSuffix suffixes)
          in
            [ "mkdir -p \"$(dirname " <> objectOutput objectExtension <> ")\" \"$(dirname " <> interfaceOutput interfaceExtension <> ")\""
            , "cp " <> built objectExtension <> " " <> objectOutput objectExtension
            , "cp " <> built interfaceExtension <> " " <> interfaceOutput interfaceExtension
            ]
    -- Each call takes the next of the script's arguments.
    let compileCommands call =
          let flagCount = T.pack (show (length (moduleCompileFlags call)))
          in
            [ ghc <> textWithoutContext ("/bin/ghc -c " <> shellQuote relativeSource <> " \"${@:1:" <> flagCount <> "}\"")
            , textWithoutContext ("shift " <> flagCount)
            ]
              <> map textWithoutContext (concatMap copyOutputs (moduleCompileOutputs call))

    let linkedTrees = linkGroups $
          [(outputDirectory options, pathText (interfaceOf dependencyDrv)) | dependencyDrv <- dependencyDrvs]
            <> [(outputDirectory options, pathText dependencyObject) | dependencyObject <- dependencyObjects]
            <> [(interfaceDirectory external, pathText (interfaceOf (compileDerivation external))) | external <- externals]
            <> map (entryTree storeDir) entries

    Right drvPath <- insertDerivation ops $ ContextDerivation
      { contextDerivationName = compileDerivationName dottedName
      , contextDerivationOutputs = outputsFromList [object, interface]
      , contextDerivationPlatform = buildPlatform options
      , contextDerivationBuilder = bash <> "/bin/bash"
      , contextDerivationArgs = V.fromList
          [ "-c"
          , bashBuilderScript $
            [ "set -eu"
            , "mkdir -p " <> textWithoutContext (shellQuote (workingDirectory options))
            , "cd " <> textWithoutContext (shellQuote (workingDirectory options))
            , "mkdir -p " <> textWithoutContext (shellQuote (outputDirectory options))
            ]
            <> linkTreesCommands linkedTrees
            <>
            -- A copy, not a link: a splice that canonicalizes its
            -- loc_filename, such as file-embed's makeRelativeToProject,
            -- would follow a link out of the package's directory.
            [ textWithoutContext $ "mkdir -p \"$(dirname " <> shellQuote relativeSource <> ")\""
            , "cp --remove-destination " <> storePathText storeDir source <> " " <> textWithoutContext (shellQuote relativeSource)
            ]
            <> concatMap compileCommands (moduleCompileCalls options)
          , "compile"
          ]
          <> V.fromList
            ( concatMap snd linkedTrees
                <> concatMap moduleCompileFlags (moduleCompileCalls options)
            )
      , contextDerivationEnv = Map.fromList $
          [ ("object", textWithoutContext $ renderPlaceholder $ createPlaceholder object)
          , ("interface", textWithoutContext $ renderPlaceholder $ createPlaceholder interface)
          , ("PATH", intercalateContext ":" (map (<> "/bin") (coreutils : map pathText (toolPaths options))))
          , ("flagInputs", intercalateContext " " (map pathText (flagInputs options)))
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
writeModuleTreeDerivation storeDir ops options treeName memo =
  writeOutputTreeDerivation storeDir ops options treeName
    [ SingleDerivedPath_Built (SingleDerivedPath_Opaque moduleDrv) outputName
    | moduleDrv <- Map.elems memo
    , outputName <- [object, interface]
    ]

-- | One @ghc@ call that compiles a non-Haskell source, such as a C file,
-- in one way.
data SourceCompileCall = SourceCompileCall
  { sourceCompileArguments :: [ContextText]
  -- ^ All of @ghc@'s arguments, the source file's included, with the
  -- store objects that they name as context.
  , sourceCompileObjectFile :: Text
  -- ^ The object file that the call writes, relative to the working
  -- directory.
  } deriving (Eq, Ord, Show)

-- | Write the derivation that compiles one non-Haskell source, such as a
-- C, C++, assembly or C-- file, with one @ghc@ call per way. Its @object@
-- output has the objects at their paths in the working directory. Each
-- call has all of its flags, so the options' 'moduleCompileCalls' and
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
    let pathText = derivedPathText storeDir
        ghc = pathText (ghcPath options)
        bash = pathText (bashPath options)
        coreutils = pathText (coreutilsPath options)
        relativeSource = T.pack sourcePath
        linkedTrees = linkGroups (map (entryTree storeDir) (workingDirectoryEntries options))
        -- Each call takes the next of the script's arguments.
        compileCommands call =
          let objectFile = shellQuote (sourceCompileObjectFile call)
              objectOutput = "\"$object\"/" <> objectFile
              argumentCount = T.pack (show (length (sourceCompileArguments call)))
          in
            [ textWithoutContext $ "mkdir -p \"$(dirname " <> objectFile <> ")\""
            , ghc <> textWithoutContext ("/bin/ghc \"${@:1:" <> argumentCount <> "}\"")
            ]
            <> map textWithoutContext
              [ "shift " <> argumentCount
              , "mkdir -p \"$(dirname " <> objectOutput <> ")\""
              , "cp " <> objectFile <> " " <> objectOutput
              ]

    Right source <- insertFileFromPath ops
      (sourceRoot <> "/" <> sourcePath)
      (storeNameify (T.pack (takeFileName sourcePath)))

    Right drvPath <- insertDerivation ops $ ContextDerivation
      { contextDerivationName = compileDerivationName relativeSource
      , contextDerivationOutputs = outputsFromList [object]
      , contextDerivationPlatform = buildPlatform options
      , contextDerivationBuilder = bash <> "/bin/bash"
      , contextDerivationArgs = V.fromList
          [ "-c"
          , bashBuilderScript $
            [ "set -eu"
            , "mkdir -p " <> textWithoutContext (shellQuote (workingDirectory options))
            , "cd " <> textWithoutContext (shellQuote (workingDirectory options))
            ]
            <> linkTreesCommands linkedTrees
            <>
            [ textWithoutContext $ "mkdir -p \"$(dirname " <> shellQuote relativeSource <> ")\""
            , "ln -sfn " <> storePathText storeDir source <> " " <> textWithoutContext (shellQuote relativeSource)
            ]
            <> concatMap compileCommands calls
          , "compile"
          ]
          <> V.fromList (concatMap snd linkedTrees <> concatMap sourceCompileArguments calls)
      , contextDerivationEnv = Map.fromList $
          [ ("object", textWithoutContext $ renderPlaceholder $ createPlaceholder object)
          , ("PATH", intercalateContext ":" (map (<> "/bin") (coreutils : map pathText (toolPaths options))))
          , ("flagInputs", intercalateContext " " (map pathText (flagInputs options)))
          , ("LANG", "C.UTF-8")
          ]
          <> substitutesEnvironment options
      }
    pure drvPath

-- | Write a derivation that copies the @object@ outputs of the given
-- source derivations into one directory tree.
writeSourceObjectTreeDerivation
  :: MonadFail m
  => StoreDir
  -> StoreOperations m
  -> CompileOptions
  -> StorePathName
  -> [StorePath]
  -> m StorePath
writeSourceObjectTreeDerivation storeDir ops options treeName sourceDrvs =
  writeOutputTreeDerivation storeDir ops options treeName
    [SingleDerivedPath_Built (SingleDerivedPath_Opaque sourceDrv) object | sourceDrv <- sourceDrvs]

-- | Write a derivation that copies the contents of the given outputs into
-- one directory tree.
writeOutputTreeDerivation
  :: MonadFail m
  => StoreDir
  -> StoreOperations m
  -> CompileOptions
  -> StorePathName
  -> [SingleDerivedPath]
  -> m StorePath
writeOutputTreeDerivation storeDir ops options treeName outputs = do
    let pathText = derivedPathText storeDir
        bash = pathText (bashPath options)
        coreutils = pathText (coreutilsPath options)

    Right drvPath <- insertDerivation ops $ ContextDerivation
      { contextDerivationName = treeName
      , contextDerivationOutputs = outputsFromList [out]
      , contextDerivationPlatform = buildPlatform options
      , contextDerivationBuilder = bash <> "/bin/bash"
      , contextDerivationArgs = V.fromList $
          [ "-c"
          , bashBuilderScript
              [ "set -eu"
              , "mkdir -p \"$out\""
              , "for output in \"$@\"; do cp -r --no-preserve=mode \"$output\"/. \"$out\"/; done"
              ]
          , "collect"
          ]
          <> map pathText outputs
      , contextDerivationEnv = Map.fromList $
          [ ("out", textWithoutContext $ renderPlaceholder $ createPlaceholder out)
          , ("PATH", coreutils <> "/bin")
          ]
          <> substitutesEnvironment options
      }
    pure drvPath

-- | Where an entry goes in the working directory, and the directory to
-- link there.
entryTree :: StoreDir -> WorkingDirectoryEntry -> (Text, ContextText)
entryTree storeDir entry =
  ( relativePath entry
  , derivedPathText storeDir (contents entry)
      <> textWithoutContext (if T.null (contentsSubpath entry) then "" else "/" <> contentsSubpath entry)
  )

-- | The directory trees to link, by destination, in the order in which
-- the destinations first appear.
linkGroups :: [(Text, ContextText)] -> [(Text, [ContextText])]
linkGroups trees =
  [ (destination, [tree | (treeDestination, tree) <- trees, treeDestination == destination])
  | destination <- nubOrdered (map fst trees)
  ]
  where
    nubOrdered = go mempty
    go _ [] = []
    go seen (x : xs)
      | x `elem` seen = go seen xs
      | otherwise = x : go (x : seen) xs

-- | One @cp -rs@ per destination, which makes writable directories for ghc
-- and symbolic links to the files in the store. The trees are the script's
-- next arguments, and a later tree wins where two have the same file.
linkTreesCommands :: [(Text, [ContextText])] -> [ContextText]
linkTreesCommands groups =
  map textWithoutContext $
    [ "mkdir -p " <> T.unwords (map (shellQuote . fst) groups) | not (null groups) ]
      <> [ "trees=(\"${@:1:" <> count <> "}\"); shift " <> count
             <> "; cp -rs --no-preserve=mode --remove-destination \"${trees[@]/%//.}\" " <> shellQuote destination <> "/"
         | (destination, trees) <- groups
         , let count = T.pack (show (length trees))
         ]

-- | Nix's @derivation@ writes @allowSubstitutes = false@ as the empty
-- string.
substitutesEnvironment :: CompileOptions -> [(Text, ContextText)]
substitutesEnvironment options
  | allowSubstitutes options = []
  | otherwise = [("allowSubstitutes", "")]

-- | A store path name for a module or file name. Such a name can have
-- characters that a store path name cannot, like an apostrophe or a
-- letter outside ASCII, and it can start with a dot.
storeNameify :: Text -> Text
storeNameify = unStorePathName . makeStorePathName storePathNameMaxLength

-- | The name of a compile derivation, short enough for the path of its
-- @interface@ output, which Nix names with @-interface@ appended.
compileDerivationName :: Text -> StorePathName
compileDerivationName = makeStorePathName (storePathNameMaxLength - T.length "-interface") . ("compile-" <>)

-- | Make a store path name of at most the given length from any text.
-- Replaces each run of invalid characters with @-@, keeps the end of a text
-- that is too long, and drops leading dots. Returns @unknown@ if nothing is
-- left.
makeStorePathName :: Int -> Text -> StorePathName
makeStorePathName maxLength text =
  either (error . show) id $ mkStorePathName $ if T.null name then "unknown" else name
  where
    name =
      T.dropWhile (== '.')
      . T.takeEnd maxLength
      . T.concat
      . map (\run -> if T.all isValidCharacter run then run else "-")
      . T.groupBy ((==) `on` isValidCharacter)
      $ text
    isValidCharacter character =
      isAsciiLower character || isAsciiUpper character || isDigit character
      || character `elem` ("+-._?=" :: String)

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
