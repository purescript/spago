-- | `spago script` command. Runs a standalone `purs` file like a script. To do
-- | that, creates a scratch workspace under `globalCachePath`, copies sources
-- | there, then runs fetch, build, bundle, then executes the bundle. Scratch
-- | workspaces are per-script, distinguished by the full path to the script's
-- | entry point file. The bundles are fingerprinted, so that a new bundle gets
-- | built when something changes.
module Spago.Command.Script
  ( BuildHashInput
  , ScriptArgs
  , ScriptMeta
  , ScriptPlan
  , hashBuild
  , buildHashInput
  , prepare
  , run
  , scriptMetaCodec
  ) where

import Spago.Prelude

import Data.Array as Array
import Data.Codec.JSON as CJ
import Data.Codec.JSON.Record as CJ.Record
import Data.Map as Map
import Data.Set as Set
import Data.String as String
import Node.FS.Sync as FS.Sync
import Registry.PackageName as PackageName
import Registry.Sha256 as Sha256
import Registry.Version as Version
import Record as Record
import Spago.Command.Build as Build
import Spago.Command.Bundle as Bundle
import Spago.Command.Fetch as Fetch
import Spago.Command.Init as Init
import Spago.Command.Run as Run
import Spago.Config as Config
import Spago.Esbuild as Esbuild
import Spago.FS as FS
import Spago.Path as Path
import Spago.Paths as Paths
import Spago.Registry as Registry
import Spago.Script.Source as Source
import Data.String.Utils (endsWith)

type ScriptArgs =
  { file :: String
  }

type ScriptPlan =
  { scriptWorkspaceRoot :: RootPath
  -- ^ Scratchpad directory serving as the root of the script's workspace. This
  -- is where we run the build, where the `.spago`, `output`, and other build
  -- artifacts are located.

  , workspace :: Config.Workspace

  , moduleName :: String
  -- ^ Name of the module declared in the script's entry point file.

  , buildHash :: String
  -- ^ A hash built from all the source files and options/flags that affect the
  -- build. Used to distinguish a build we already ran before from a new one.

  , bundlePath :: LocalPath
  -- ^ The path to the bundled script output file.
  }

-- | Input for `ScriptPlan.buildHash` - everything that affects the script
-- | build. If any of these fields are different, it means the script needs to
-- | be rebuilt. If the same - it means we can reuse a pre-existing bundle.
type BuildHashInput =
  { packageSet :: Version
  , compiler :: Version
  , dependencies :: Array PackageName
  , entryPointModuleName :: String
  , sources :: Array String
  }

type ScriptMeta =
  { executorVersion :: Int
  -- ^ This is the version of this very code, in this very module. The version
  -- of the code that Spago uses to execute the script. When we change how the
  -- bundle building works, we bump up this version, so the scratch workspaces
  -- and bundles get rebuilt on next run.

  , entryPoint :: String
  -- ^ Full path to the script's original entry point.
  }

scriptMetaCodec :: CJ.Codec ScriptMeta
scriptMetaCodec = CJ.named "ScriptMeta" $ CJ.Record.object
  { executorVersion: CJ.int
  , entryPoint: CJ.string
  }

executorVersion :: Int
executorVersion = 1

scriptFetchOpts :: Fetch.FetchOpts
scriptFetchOpts =
  { packages: []
  , ensureRanges: false
  , isTest: false
  , isRepl: false
  , writeLockfile: false
  }

run :: ∀ a. ScriptArgs -> Spago (Registry.RegistryEnv a) Unit
run args = do
  plan <- prepare args
  node <- Run.getNode
  cwd <- Paths.cwd

  logDebug $ "Script workspace: " <> Path.quote plan.scriptWorkspaceRoot
  bundleExists <- FS.exists plan.bundlePath
  logDebug $ (if bundleExists then "Reusing" else "Building") <> " script bundle: " <> Path.quote plan.bundlePath
  unless bundleExists $ buildBundle plan

  Run.runFile
    { node
    , file: Path.toGlobal plan.bundlePath
    , execArgs: []
    , cwd
    , failureMessage: "Script execution failed."
    }

buildBundle :: ∀ a. ScriptPlan -> Spago (Registry.RegistryEnv a) Unit
buildBundle plan = do
  env <- ask
  let fetchEnv = Record.union { workspace: plan.workspace, rootPath: plan.scriptWorkspaceRoot } env

  logDebug "Fetching script dependencies"
  dependencies <- runSpago fetchEnv (Fetch.run scriptFetchOpts)

  let
    buildEnv =
      { logOptions: env.logOptions
      , rootPath: plan.scriptWorkspaceRoot
      , purs: env.purs
      , git: env.git
      , dependencies
      , workspace: plan.workspace
      , strictWarnings: Nothing
      , pedanticPackages: false
      }

  logDebug "Compiling script"
  built <- runSpago buildEnv (Build.run { depsOnly: false, pursArgs: [], jsonErrors: false })
  unless built $ die "Building the script failed."

  logDebug "Bundling script"
  esbuild <- Esbuild.getEsbuild
  FS.mkdirp (plan.scriptWorkspaceRoot </> "bundles")
  let
    tempBundleFile = plan.scriptWorkspaceRoot </> "bundles" </> (plan.buildHash <> ".js.tmp")
    bundleOptions =
      { minify: false
      , sourceMaps: false
      , module: plan.moduleName
      , outfile: Path.toRaw tempBundleFile
      , force: true
      , platform: Config.BundleNode
      , type: Config.BundleApp
      , extraArgs: []
      }
    bundleEnv =
      { esbuild
      , logOptions: env.logOptions
      , rootPath: plan.scriptWorkspaceRoot
      , bundleOptions
      , workspace: plan.workspace
      , selected: unsafeFromJust plan.workspace.selected
      , purs: env.purs
      , dependencies
      }
  runSpago bundleEnv Bundle.run
  FS.moveSync
    { src: tempBundleFile
    , dst: plan.bundlePath
    }
  logDebug $ "Script bundle written to " <> Path.quote plan.bundlePath

prepare :: ∀ a. { file :: String } -> Spago (Registry.RegistryEnv a) ScriptPlan
prepare { file } = do
  entryPointPath <- canonicalize file
  logDebug $ "Script entry point: " <> Path.quote entryPointPath

  let entryPointFile = Path.toRaw entryPointPath
  unless (entryPointFile # endsWith ".purs") do
    die [ "Script file must have a .purs extension: " <> entryPointFile ]

  source <- FS.readTextFile entryPointPath
  script <- Source.parseScript source # either die pure

  pathHash <- sha256Digest entryPointFile
  scriptWorkspaceRoot <- Path.mkRoot $ Paths.globalCachePath </> "script" </> String.take 16 pathHash
  logDebug $ "Script workspace root: " <> Path.quote scriptWorkspaceRoot

  srcDir <- ensureScratch scriptWorkspaceRoot entryPointPath
  writeModule srcDir 0 script.moduleName script.body

  packageSetVersion <- Registry.findPackageSet Nothing
  logDebug $ "Script package set: " <> Version.print packageSetVersion
  { purs } <- ask
  let
    packageName = unsafeFromRight $ PackageName.parse "script"
    coreConfig = Init.defaultConfig
      { name: packageName
      , withWorkspace: Just { setVersion: Just packageSetVersion }
      , testModuleName: "Test.Main"
      }
    packageConfig = unsafeFromJust coreConfig.package
    workspacePackage =
      { path: scriptWorkspaceRoot </> ""
      , package: packageConfig
      , doc: Nothing
      , hasTests: false
      }
    workspacePackages = Map.singleton packageName workspacePackage

  workspace <- Config.loadWorkspaceFromConfig
    { coreConfig
    , rootPath: scriptWorkspaceRoot
    , workspacePackages
    , selected: Just workspacePackage
    , doc: Nothing
    , eitherLockfile: Left "no lockfile: synthetic script workspace"
    }

  hash <- hashBuild
    { packageSet: packageSetVersion
    , compiler: purs.version
    , dependencies: packageConfig.dependencies # unwrap # Map.keys # Set.toUnfoldable
    , entryPointModuleName: script.moduleName
    , sources: [ script.body ]
    }

  let buildHash = String.take 32 hash

  pure
    { scriptWorkspaceRoot
    , workspace
    , moduleName: script.moduleName
    , buildHash
    , bundlePath: scriptWorkspaceRoot </> "bundles" </> (buildHash <> ".js")
    }

canonicalize :: ∀ a. String -> Spago (LogEnv a) GlobalPath
canonicalize file = do
  let path = Path.global file
  unlessM (FS.exists path) $ die [ "Script file not found: " <> file ]
  Path.global <$> liftEffect (FS.Sync.realpath $ Path.toRaw path)

ensureScratch :: ∀ a. RootPath -> GlobalPath -> Spago (LogEnv a) LocalPath
ensureScratch scriptWorkspaceRoot entryPointPath = do
  let
    scratchRoot = Path.toGlobal scriptWorkspaceRoot
    entryPointFile = Path.toRaw entryPointPath
    metaPath = scratchRoot </> "script-meta.json"

  logDebug $ "Reading script workspace metadata from " <> Path.quote metaPath
  metaExists <- FS.exists metaPath
  meta <-
    if metaExists then liftAff (FS.readJsonFile scriptMetaCodec metaPath)
    else pure (Left "missing")

  case meta of
    Right m | m == { executorVersion, entryPoint: entryPointFile } -> do
      logDebug "Reusing script workspace"
      pure unit
    _ -> do
      logDebug "Rebuilding script workspace"
      FS.removeTree scratchRoot
      FS.mkdirp scratchRoot
      liftAff $ FS.writeJsonFile scriptMetaCodec metaPath
        { executorVersion, entryPoint: entryPointFile }

  let srcDir = scriptWorkspaceRoot </> "src"
  FS.removeTree srcDir
  FS.mkdirp srcDir
  pure srcDir

writeModule :: ∀ a. LocalPath -> Int -> String -> String -> Spago (LogEnv a) Unit
writeModule srcDir index moduleName body = do
  let modulePath = show index <> "-" <> moduleName <> ".purs"
  FS.writeTextFile (srcDir </> modulePath) body

sha256Digest :: ∀ m. MonadEffect m => String -> m String
sha256Digest input = do
  hash <- Sha256.hashString input
  pure $ String.drop 7 (Sha256.print hash)
    # String.replaceAll (String.Pattern "/") (String.Replacement "_")
    # String.replaceAll (String.Pattern "+") (String.Replacement "-")

buildHashInput :: BuildHashInput -> String
buildHashInput { packageSet, compiler, dependencies, entryPointModuleName, sources } =
  String.joinWith "\n"
    [ "spago-script-v" <> show executorVersion
    , "package-set: " <> Version.print packageSet
    , "compiler: " <> Version.print compiler
    , "dependencies: " <> String.joinWith "," (PackageName.print <$> Array.sort dependencies)
    , "module: " <> entryPointModuleName
    ]
    <> "\n"
    <> String.joinWith "\n---\n" sources

hashBuild :: ∀ m. MonadEffect m => BuildHashInput -> m String
hashBuild input = sha256Digest (buildHashInput input)
