module Test.Spago.Build
  ( spec
  , lockfileSpec
  ) where

import Test.Prelude

import Data.Foldable (fold)
import Data.String as String
import Node.Platform as Platform
import Node.Process as Process
import Spago.Command.Init as Init
import Spago.Core.Config as Config
import Spago.FS as FS
import Spago.Paths as Paths
import Test.Spago.Build.BuildInfo as BuildInfo
import Test.Spago.Build.Monorepo as Monorepo
import Test.Spago.Build.Pedantic as Pedantic
import Test.Spec (Spec)
import Test.Spec as Spec
import Test.Spec.Assertions as Assert
import Test.Spec.Assertions.String (shouldContain)

spec :: CommandLocks -> Spec Unit
spec sem = Spec.parallel $ Spec.around (withBuildLock sem) do
  Spec.describe "build" do

    Spec.it "builds successfully, passes options to purs, uses different output folder, and --strict causes failure" \{ spago, fixture, testCwd } -> do
      spago [ "init" ] >>= shouldBeSuccess

      -- builds successfully
      spago [ "build" ] >>= shouldBeSuccess

      -- passes options to purs
      spago [ "build", "--purs-args", "--verbose-errors", "--purs-args", "--comments" ] >>= shouldBeSuccess

      -- can use a different output folder
      spago [ "build", "--output", "myOutput" ] >>= shouldBeSuccess
      FS.exists (testCwd </> "myOutput") `Assert.shouldReturn` true

      -- --strict causes build to fail if there are warnings
      let srcMain = testCwd </> "src" </> "Main.purs"
      FS.unlink srcMain
      FS.copyFile
        { src: fixture "check-strict.purs"
        , dst: srcMain
        }
      spago [ "build", "--strict" ] >>= shouldBeFailure

      -- having 'strict: true' in a package config fails the build if there are warnings
      let spagoYaml = testCwd </> "spago.yaml"
      FS.unlink spagoYaml
      FS.copyFile
        { src: fixture "check-strict.yaml"
        , dst: spagoYaml
        }
      spago [ "build" ] >>= shouldBeFailure

    Spec.it "exits when purs exits non-ok, rejects --json-errors, and respects --censor-stats" \{ spago, fixture, testCwd } -> do
      spago [ "init", "--name", "aaa" ] >>= shouldBeSuccess

      -- exits when purs exits non-ok
      spago [ "build", "--purs-args", "--non-existent" ] >>=
        checkOutputs'
          { stdoutFile: Nothing
          , stderrFile: Just (fixture "purs-not-ok.txt")
          , result: isLeft
          , sanitize:
              String.trim
                >>> String.replaceAll (String.Pattern "Usage: purs.bin") (String.Replacement "Usage: purs")
                >>> String.replaceAll (String.Pattern "\r\n") (String.Replacement "\n")
          }

      -- can't pass the --json-errors flag to purs
      -- Delete lockfile so the fixture's "No lockfile found" message matches
      FS.unlink (testCwd </> "spago.lock")
      spago [ "build", "--purs-args", "--json-errors" ] >>= shouldBeFailureErr (fixture "json-errors-err.txt")

      -- respects the --censor-stats flag
      spago [ "build" ] >>= shouldBeSuccess
      spago [ "build", "--censor-stats" ] >>= shouldBeSuccessErr (fixture "censor-stats-output.txt")

    Spec.it "builds a solver-only package without overwriting explicit dependency constraints (#1423)" \{ spago, testCwd } -> do
      spago [ "init", "--name", "aaa", "--use-solver" ] >>= shouldBeSuccess
      let configPath = testCwd </> "spago.yaml"
      FS.writeTextFile configPath
        """
package:
  name: aaa
  dependencies:
    - console
    - effect: "4.0.0"
    - prelude: ">=6.0.0 <8.0.0" # Keep support for older versions
  test:
    main: Test.Main
    dependencies:
      - effect: ">=4.0.0 <4.0.1"
      - assert: ">=6.0.0 <7.0.0"
workspace: {}
"""
      spago [ "build" ] >>= shouldBeSuccess
      config <- FS.readTextFile configPath
      config `shouldContain` "- console:"
      config `shouldContain` "- effect: \"4.0.0\""
      config `shouldContain` "- prelude: \">=6.0.0 <8.0.0\" # Keep support for older versions"
      config `shouldContain` "- assert: \">=6.0.0 <7.0.0\""

      -- Reuse the lockfile, including with explicit range insertion and --pure.
      for_ [ [ "build" ], [ "build", "--ensure-ranges" ], [ "build", "--pure" ] ] \args -> do
        spago args >>= shouldBeSuccess
        FS.readTextFile configPath `Assert.shouldReturn` config

    Spec.it "builds a solver-only package when the source solve alone would pick a newer version than the one the tests need (#1430)" \{ spago, testCwd } -> do
      spago [ "init", "--name", "aaa", "--use-solver" ] >>= shouldBeSuccess
      -- `effect` is pinned to 4.0.0 for the source, while the test-only
      -- dependency `assert` accepts any `effect` in the 4.x range. The source
      -- and the tests have to agree on a single version of `effect`, even though
      -- a newer one (4.0.1) is available and an independent test solve picks it.
      FS.writeTextFile (testCwd </> "spago.yaml")
        """
package:
  name: aaa
  dependencies:
    - console
    - effect: "4.0.0"
    - prelude
  test:
    main: Test.Main
    dependencies:
      - assert: ">=6.0.0 <7.0.0"
workspace:
  extraPackages: {}
"""
      spago [ "build" ] >>= shouldBeSuccess
      lockfile <- FS.readTextFile (testCwd </> "spago.lock")
      lockfile `shouldContain` lockfileRegistryEntry "effect" "4.0.0"

    Spec.it "builds a solver-only package when the tests need an older version than the one the source solve alone would pick (#1430)" \{ spago, testCwd } -> do
      spago [ "init", "--name", "aaa", "--use-solver" ] >>= shouldBeSuccess
      -- The source accepts any `effect` in the 4.x range, which on its own
      -- resolves to 4.0.1, but the tests require 4.0.0: the source and the tests
      -- have to be solved together to find that version.
      FS.writeTextFile (testCwd </> "spago.yaml")
        """
package:
  name: aaa
  dependencies:
    - console
    - effect: ">=4.0.0 <5.0.0"
    - prelude
  test:
    main: Test.Main
    dependencies:
      - effect: "4.0.0"
workspace:
  extraPackages: {}
"""
      spago [ "build" ] >>= shouldBeSuccess
      lockfile <- FS.readTextFile (testCwd </> "spago.lock")
      lockfile `shouldContain` lockfileRegistryEntry "effect" "4.0.0"

    Spec.it "builds a solver-only package when only a transitive dependency of the tests needs an older version (#1430)" \{ spagoIn, testCwd } -> do
      let
        consumerDir = testCwd </> "consumer"
        libDir = testCwd </> "lib"
      FS.mkdirp consumerDir
      spagoIn consumerDir [ "init", "--name", "consumer", "--use-solver" ] >>= shouldBeSuccess
      -- The source depends on any `effect`, which on its own resolves to 4.0.1.
      -- The tests depend on a local package that needs `effect` 4.0.0: that is
      -- the version that the whole workspace package has to use.
      FS.writeTextFile (consumerDir </> "spago.yaml")
        """
package:
  name: consumer
  dependencies:
    - console
    - effect
    - prelude
  test:
    main: Test.Main
    dependencies:
      - lib
workspace:
  extraPackages:
    lib:
      path: ../lib
"""
      FS.mkdirp (libDir </> "src")
      FS.writeTextFile (libDir </> "spago.yaml")
        """
package:
  name: lib
  dependencies:
    - effect: "4.0.0"
    - prelude
workspace: {}
"""
      FS.writeTextFile (libDir </> "src" </> "Lib.purs")
        """
module Lib where

import Prelude

import Effect (Effect)

lib :: Effect Unit
lib = pure unit
"""
      spagoIn consumerDir [ "build" ] >>= shouldBeSuccess
      lockfile <- FS.readTextFile (consumerDir </> "spago.lock")
      lockfile `shouldContain` lockfileRegistryEntry "effect" "4.0.0"

    Spec.it "reports a solver-only package whose source and test dependencies require non-overlapping ranges (#1430)" \{ spago, testCwd } -> do
      spago [ "init", "--name", "aaa", "--use-solver" ] >>= shouldBeSuccess
      FS.writeTextFile (testCwd </> "spago.yaml")
        """
package:
  name: aaa
  dependencies:
    - console
    - effect: "4.0.0"
    - prelude
  test:
    main: Test.Main
    dependencies:
      - effect: "4.0.1"
workspace:
  extraPackages: {}
"""
      result <- spago [ "build" ]
      result # shouldBeFailure
      let stderr = either _.stderr _.stderr result
      stderr `shouldContain` "these packages are required in non-overlapping ranges by the source and the test dependencies"
      stderr `shouldContain` "- effect: >=4.0.0 <4.0.1 in the dependencies, >=4.0.1 <4.0.2 in the test dependencies"

    Spec.it "can build with a local custom package set" \{ spago, fixture, testCwd } -> do
      spago [ "init" ] >>= shouldBeSuccess
      FS.unlink (testCwd </> "spago.yaml")
      FS.copyFile { src: fixture "local-package-set-config.yaml", dst: testCwd </> "spago.yaml" }
      FS.copyFile { src: fixture "local-package-set.json", dst: testCwd </> "local-package-set.json" }
      spago [ "build" ] >>= shouldBeSuccess

    Spec.it "can build with a local custom package set in a parent directory" \{ spagoIn, fixture, testCwd } -> do
      FS.copyFile { src: fixture "local-package-set.json", dst: testCwd </> "local-package-set.json" }
      let subdir = testCwd </> "subdir"
      FS.mkdirp subdir
      spagoIn subdir [ "init" ] >>= shouldBeSuccess
      FS.unlink $ subdir </> "spago.yaml"
      FS.copyFile { src: fixture "local-package-set-config2.yaml", dst: subdir </> "spago.yaml" }
      spagoIn subdir [ "build" ] >>= shouldBeSuccess

    Spec.it "there's only one output folder in a monorepo" \{ spago, testCwd } -> do
      spago [ "init" ] >>= shouldBeSuccess
      _ <- makeSubpackage testCwd { name: "subpackage", moduleName: "Subpackage" }
      spago [ "build" ] >>= shouldBeSuccess
      spago [ "build", "-p", "subpackage" ] >>= shouldBeSuccess
      FS.exists (testCwd </> "output") `Assert.shouldReturn` true
      FS.exists (testCwd </> "subpackage" </> "output") `Assert.shouldReturn` false

    Spec.it "should censor warnings with given errorcode and prefix messsage" \{ spago, fixture, testCwd } -> do
      FS.copyTree { src: fixture "build/censor-warnings", dst: testCwd </> "." }

      let
        remainingWarningPath = [ escapePathInErrMsg [ "src", "Main.purs:5:1" ] ]
        filteredWarningPath =
          [ escapePathInErrMsg [ "src", "Main.purs:3:1" ]
          , escapePathInErrMsg [ "src", "Main.purs:10:6" ]
          ]

        shouldHaveWarning = assertWarning remainingWarningPath true
        shouldNotHaveWarning = assertWarning filteredWarningPath false

      spago [ "build" ] >>= check
        { stdout: mempty
        , stderr: fold <<< flap [ shouldHaveWarning, shouldNotHaveWarning ]
        , result: isRight
        }

    Spec.it "should censor UserDefinedWarning with byPrefix matching just the user content" \{ spago, fixture, testCwd } -> do
      FS.copyTree { src: fixture "build/censor-user-defined-warning", dst: testCwd </> "." }

      let
        warningTexts =
          [ escapePathInErrMsg [ "src", "Main.purs" ]
          , "UserDefinedWarning"
          , "A custom warning occurred while solving type class constraints"
          , "This is a custom warning that should be censored"
          ]
        shouldHaveWarning = assertWarning warningTexts true
        shouldNotHaveWarning = assertWarning warningTexts false

      -- First, verify the warning IS censored with byPrefix matching user content
      spago [ "build" ] >>= check
        { stdout: mempty
        , stderr: shouldNotHaveWarning
        , result: isRight
        }

      -- Now remove the censor config and verify the warning DOES appear
      FS.unlink $ testCwd </> "spago.yaml"
      FS.moveSync { src: testCwd </> "spago-no-censor.yaml", dst: testCwd </> "spago.yaml" }
      rmRf $ testCwd </> "output"
      spago [ "build" ] >>= check
        { stdout: mempty
        , stderr: shouldHaveWarning
        , result: isRight
        }

    Spec.it "compiles with the specified backend" \{ spago, fixture, testCwd } -> do
      spago [ "init" ] >>= shouldBeSuccess
      let
        conf = Init.defaultConfig
          { name: mkPackageName "subpackage"
          , testModuleName: "Test.Main"
          , withWorkspace: Just
              { setVersion: Just $ mkVersion "0.0.1"
              }
          }
      FS.writeYamlFile Config.configCodec (testCwd </> "spago.yaml")
        (conf { workspace = conf.workspace # map (_ { backend = Just { cmd: "echo", args: Just [ "hello" ] } }) })

      spago [ "build", "-v" ] >>= shouldBeSuccess
      spago [ "run" ] >>= shouldBeSuccessErr (fixture "alternate-backend-output.txt")

      -- We also make sure that no js files are produced, only corefn
      FS.exists (testCwd </> "output" </> "Main" </> "index.js") `Assert.shouldReturn` false
      FS.exists (testCwd </> "output" </> "Main" </> "corefn.json") `Assert.shouldReturn` true

    Spec.it "passing the --codegen flag to purs fails" \{ spago, fixture } -> do
      spago [ "init", "--name", "7368613235362d68766258694c614d517a3667747a58725778" ] >>= shouldBeSuccess
      spago [ "build" ] >>= shouldBeSuccess
      spago [ "build", "--purs-args", "--codegen", "--purs-args", "corefn" ] >>= shouldBeFailureErr (fixture "codegen-opt.txt")

    Spec.it "passing the --ensure-ranges flag without package selection adds ranges to root package when it exists" \{ spago, testCwd } -> do
      spago [ "init", "--package-set", "0.0.1" ] >>= shouldBeSuccess
      spago [ "build", "--ensure-ranges" ] >>= shouldBeSuccess
      spagoYaml <- FS.readTextFile (testCwd </> "spago.yaml")
      spagoYaml `shouldContain` "- prelude: \">=6.0.1 <7.0.0\""

    Spec.it "failed build with many warnings and --json-errors does not truncate output" \{ spago, fixture, testCwd } -> do
      FS.copyTree { src: fixture "build/json-truncated-many-warnings", dst: testCwd </> "." }
      spago [ "build", "--json-errors" ] >>= shouldBeFailureOutput case Process.platform of
        Just Platform.Win32 -> fixture "build/json-truncated-many-warnings/warnings-windows.json"
        _ -> fixture "build/json-truncated-many-warnings/warnings.json"

    Spec.it "building with old-format config files works, as well as migrating them" \{ spago, fixture, testCwd } -> do
      FS.copyTree { src: fixture "build/migrate-config", dst: testCwd </> "." }
      spago [ "build" ] >>= shouldBeSuccess
      spago [ "build" ] >>= shouldBeSuccessErr (fixture "build/migrate-config/unmigrated-warning.txt")
      spago [ "build", "--migrate" ] >>= shouldBeSuccessErr (fixture "build/migrate-config/migrating-output.txt")
      spago [ "build" ] >>= shouldBeSuccessErr (fixture "build/migrate-config/migrated-output.txt")
      checkFixture (testCwd </> "spago.yaml") (fixture "build/migrate-config/migrated-spago.yaml")

    Spec.it "#1148: outputs errors and warnings after build" \{ spagoIn, fixture, testCwd } -> do
      let
        shouldBeSuccessErr' = checkOutputsWithPathSeparatorPatchErr isRight
        shouldBeFailureErr' = checkOutputsWithPathSeparatorPatchErr isLeft

        checkOutputsWithPathSeparatorPatchErr result expectedFixture =
          checkOutputs'
            { stdoutFile: Nothing
            , stderrFile: Just $ fixture expectedFixture
            , result
            , sanitize: sanitizePlatformOutput >>> normalizeCompileOrder 2
            }

      FS.copyTree { src: fixture "build/1148-warnings-diff-errors", dst: testCwd </> "." }

      let errorsDir = testCwd </> "errors"
      spagoIn errorsDir [ "install" ] >>= shouldBeSuccess
      spagoIn errorsDir [ "build" ] >>= shouldBeFailureErr' "build/1148-warnings-diff-errors/errors/expected-stderr.txt"

      let warningsDir = testCwd </> "warnings"
      spagoIn warningsDir [ "install" ] >>= shouldBeSuccess
      spagoIn warningsDir [ "build" ] >>= shouldBeSuccessErr' "build/1148-warnings-diff-errors/warnings/expected-stderr.txt"

    Pedantic.spec

    Monorepo.spec

    BuildInfo.spec

-- | Lockfile tests that touch global shared state (rmRf registryPath).
-- | Must run sequentially, not in parallel with other tests.
lockfileSpec :: CommandLocks -> Spec Unit
lockfileSpec sem = Spec.around (withBuildLock sem) do
  Spec.describe "lockfile" do
    Spec.it "building with a lockfile doesn't need the Registry repo" \{ spago, fixture, testCwd } -> do
      spago [ "init", "--name", "aaa", "--package-set", "33.0.0" ] >>= shouldBeSuccess
      spago [ "build" ] >>= shouldBeSuccess
      -- Check that we have written the lockfile
      checkFixture (testCwd </> "spago.lock") (fixture "spago.lock")
      -- Then remove the registry repo
      rmRf Paths.registryPath
      -- And check that we can still build
      spago [ "build" ] >>= shouldBeSuccess
      -- And that we still don't have the registry
      FS.exists Paths.registryPath `Assert.shouldReturn` false

    Spec.it "using the --pure flag does not refresh the lockfile" \{ spago, fixture, testCwd } -> do
      spago [ "init", "--name", "aaa", "--package-set", "33.0.0" ] >>= shouldBeSuccess
      spago [ "build" ] >>= shouldBeSuccess
      -- Check that we have written the lockfile
      checkFixture (testCwd </> "spago.lock") (fixture "spago.lock")
      -- Update the config
      let
        conf = Init.defaultConfig
          { name: mkPackageName "aaa"
          , testModuleName: "Test.Main"
          , withWorkspace: Just { setVersion: Just $ mkVersion "33.0.0" }
          }
      FS.writeYamlFile Config.configCodec (testCwd </> "spago.yaml")
        (conf { package = conf.package # map (\pkg -> pkg { dependencies = pkg.dependencies <> mkDependencies [ "maybe" ] }) })
      -- Check that building with --pure does not refresh the lockfile
      spago [ "build", "--pure" ] >>= shouldBeSuccess
      checkFixture (testCwd </> "spago.lock") (fixture "spago.lock")

    Spec.it "lockfile is refreshed when the local package set changes" \{ spago, fixture, testCwd } -> do
      FS.copyTree { src: fixture "build/local-package-set-lockfile", dst: testCwd </> "." }
      spago [ "build" ] >>= shouldBeSuccess
      checkFixture (testCwd </> "spago.lock") (fixture "build/local-package-set-lockfile/spago.lock.old")
      FS.moveSync { src: testCwd </> "local-package-set.json", dst: testCwd </> "old-package-set.json" }
      FS.moveSync { src: testCwd </> "new-package-set.json", dst: testCwd </> "local-package-set.json" }
      spago [ "build" ] >>= shouldBeSuccess
      checkFixture (testCwd </> "spago.lock") (fixture "build/local-package-set-lockfile/spago.lock.new")

-- | The part of a lockfile that records a package from the registry at a given version.
lockfileRegistryEntry :: String -> String -> String
lockfileRegistryEntry name version =
  "\"" <> name <> "\": {\n      \"type\": \"registry\",\n      \"version\": \"" <> version <> "\","
