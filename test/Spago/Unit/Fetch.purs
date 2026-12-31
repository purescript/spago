module Test.Spago.Unit.Fetch where

import Test.Prelude

import Data.Map as Map
import Effect.Aff.AVar as AVar
import Effect.Now as Now
import Registry.PackageName as PackageName
import Registry.Version as Version
import Spago.Command.Fetch as Fetch
import Spago.Config as Config
import Spago.Core.Config as Core
import Spago.Db as Db
import Spago.FS as FS
import Spago.Log (LogVerbosity(..))
import Spago.Path as Path
import Spago.Registry as Registry
import Test.Spec (Spec)
import Test.Spec as Spec
import Test.Spec.Assertions (shouldReturn)

spec :: Spec Unit
spec = Spec.describe "Fetch" do
  Spec.it "does not write a lockfile when writeLockfile is false" do
    tempDir <- mkTemp
    FS.mkdirp tempDir
    rootPath <- Path.mkRoot tempDir
    startingTime <- liftEffect Now.now
    db <- liftEffect $ Db.connect
      { database: Path.toGlobal rootPath </> "test.sqlite"
      , logger: \_ -> pure unit
      }
    registryBox <- liftAff $ AVar.empty
    registryLock <- liftAff $ AVar.new unit
    let
      packageName = unsafeFromRight $ PackageName.parse "test-script"
      packageConfig =
        { name: packageName
        , description: Nothing
        , dependencies: Core.Dependencies Map.empty
        , build: Nothing
        , bundle: Nothing
        , run: Nothing
        , test: Nothing
        , publish: Nothing
        }
      workspacePackage =
        { path: rootPath </> "test-script"
        , package: packageConfig
        , doc: Nothing
        , hasTests: false
        }

      workspace :: Config.Workspace
      workspace =
        { selected: Just workspacePackage
        , packageSet:
            { buildType: Config.PackageSetBuild
                { address: Core.SetFromRegistry { registry: unsafeFromRight $ Version.parse "75.3.0" }
                , content: Map.empty
                , compiler: Core.widestRange
                }
                (Map.singleton packageName (Config.WorkspacePackage workspacePackage))
            , lockfile: Left "test lockfile"
            }
        , compatibleCompiler: Core.widestRange
        , backend: Nothing
        , buildOptions:
            { output: Nothing
            , censorLibWarnings: Nothing
            , censorProjectWarnings: Nothing
            , censorTestWarnings: Nothing
            , statVerbosity: Nothing
            }
        , doc: Nothing
        , workspaceConfig:
            { packageSet: Nothing
            , extraPackages: Nothing
            , backend: Nothing
            , buildOpts: Nothing
            }
        , rootPackage: Just packageConfig
        }
      env =
        { getRegistry: Registry.getRegistryFns registryBox registryLock
        , workspace
        , logOptions: { color: false, verbosity: LogQuiet, startingTime }
        , rootPath
        , offline: Offline
        , purs: { cmd: Path.global "purs", version: unsafeFromRight $ Version.parse "0.15.16" }
        , git: { cmd: Path.global "git", version: "test" }
        , db
        }

    dependencies <- runSpago env $ Fetch.run
      { packages: []
      , ensureRanges: false
      , isTest: false
      , isRepl: false
      , writeLockfile: false
      }

    let packageDeps = Map.lookup packageName dependencies
    (packageDeps <#> _.core <#> Map.isEmpty) `shouldEqual` Just true
    (packageDeps <#> _.test <#> Map.isEmpty) `shouldEqual` Just true
    FS.exists (rootPath </> "spago.lock") `shouldReturn` false
