module Test.Spago.Unit.Script where

import Test.Prelude

import Data.Array as Array
import Data.String as String
import Registry.PackageName as PackageName
import Spago.Command.Script as ScriptCommand
import Spago.Script.Source as Source
import Test.Spec (Spec)
import Test.Spec as Spec
import Test.Spec.Assertions as Assert
import Test.Spec.Assertions.String (shouldContain)

spec :: Spec Unit
spec = Spec.describe "Script.Source" do

  Spec.it "reads the module name, not just Main" do
    "module Script.Hello where\n\nmain = pure unit" `shouldSucceedWith` \source ->
      source.moduleName `shouldEqual` "Script.Hello"

  Spec.it "rewrites a shebang without changing line numbers" do
    let input = "#!/usr/bin/env node\nmodule Script.Hello where\nmain = pure unit"
    input `shouldSucceedWith` \source -> do
      source.body `shouldEqual` "--#!/usr/bin/env node\nmodule Script.Hello where\nmain = pure unit"
      source.moduleName `shouldEqual` "Script.Hello"

  Spec.it "rewrites a shebang without a trailing newline" do
    let input = "#!/usr/bin/env node\nmodule Script.Hello where\nmain = pure unit\n"
    input `shouldSucceedWith` \source ->
      source.body `shouldEqual` "--#!/usr/bin/env node\nmodule Script.Hello where\nmain = pure unit\n"

  Spec.it "accepts CRLF input" do
    let input = "#!/usr/bin/env node\r\nmodule Script.Hello where\r\nmain = pure unit\r\n"
    input `shouldSucceedWith` \source ->
      source.moduleName `shouldEqual` "Script.Hello"

  Spec.it "collects include paths from multiple lines" do
    let
      input = String.joinWith "\n"
        [ "-- #include: Foo.purs ../Bar.purs"
        , "-- #include: /path/to/Qux.purs"
        , "module Script.Hello where"
        , "main = pure unit"
        ]
    input `shouldSucceedWith` \source ->
      source.includes `shouldEqual` [ "Foo.purs", "../Bar.purs", "/path/to/Qux.purs" ]

  Spec.it "rejects an include after the module header" do
    let
      input = String.joinWith "\n"
        [ "module Script.Hello where"
        , "main = pure unit"
        , "-- #include: Foo.purs"
        ]
    input `shouldFailWith` \errors ->
      String.joinWith "\n" errors `shouldContain` "before the module header"

  Spec.it "rejects an empty include directive" do
    "-- #include:\nmodule Script.Hello where\nmain = pure unit" `shouldFailWith` \errors ->
      String.joinWith "\n" errors `shouldContain` "empty `#include` directive"

  Spec.it "collects packages from a from directive" do
    let
      input = String.joinWith "\n"
        [ "module Script.Hello where"
        , "import Data.Map as Map -- #from: ordered-collections"
        , "main = pure unit"
        ]
    input `shouldSucceedWith` \source ->
      (source.dependencies <#> PackageName.print) `shouldEqual` [ "ordered-collections" ]

  Spec.it "ignores from directives outside import lines" do
    let
      input = String.joinWith "\n"
        [ "-- #from: ordered-collections"
        , "module Script.Hello where"
        , "main = pure unit"
        ]
    input `shouldSucceedWith` \source ->
      Array.null source.dependencies `shouldEqual` true

  Spec.it "deduplicates repeated packages" do
    let
      input = String.joinWith "\n"
        [ "module Script.Hello where"
        , "import Data.Map as Map -- #from: ordered-collections, ordered-collections"
        , "main = pure unit"
        ]
    input `shouldSucceedWith` \source ->
      (source.dependencies <#> PackageName.print) `shouldEqual` [ "ordered-collections" ]

  Spec.it "rejects an invalid package name" do
    let
      input = String.joinWith "\n"
        [ "module Script.Hello where"
        , "import Data.Map as Map -- #from: ordered_collections"
        , "main = pure unit"
        ]
    input `shouldFailWith` \errors ->
      String.joinWith "\n" errors `shouldContain` "ordered_collections"

  Spec.it "rejects a module without main" do
    "module Script.Hello where\nfoo = unit" `shouldFailWith` \errors ->
      String.joinWith "\n" errors `shouldContain` "does not declare `main`"

  Spec.it "rejects a module that does not export main" do
    "module Script.Hello (foo) where\nfoo = unit\nmain = unit" `shouldFailWith` \errors ->
      String.joinWith "\n" errors `shouldContain` "does not export `main`"

  Spec.it "rejects source without a module header" do
    "main = pure unit" `shouldFailWith` \errors ->
      Array.null errors `shouldEqual` false

  Spec.it "hashes every build input" do
    let
      input =
        { packageSet: mkVersion "75.3.0"
        , compiler: mkVersion "0.15.16"
        , dependencies: [ mkPackageName "prelude", mkPackageName "effect" ]
        , entryPointModuleName: "Script.Hello"
        , sources: [ "module Script.Hello where\nmain = pure unit" ]
        }
    hash1 <- ScriptCommand.hashBuild input
    hash2 <- ScriptCommand.hashBuild input
    hash1 `shouldEqual` hash2

    changedSource <- ScriptCommand.hashBuild
      input { sources = [ "module Script.Hello where\nmain = pure unit\n" ] }
    (hash1 == changedSource) `shouldEqual` false

    changedPackageSet <- ScriptCommand.hashBuild
      input { packageSet = mkVersion "75.4.0" }
    (hash1 == changedPackageSet) `shouldEqual` false

shouldSucceedWith :: String -> (Source.ScriptSource -> Aff Unit) -> Aff Unit
shouldSucceedWith input k = case Source.parseScript input of
  Left errors -> Assert.fail $ "Expected success, got: " <> show errors
  Right source -> k source

shouldFailWith :: String -> (Array String -> Aff Unit) -> Aff Unit
shouldFailWith input k = case Source.parseScript input of
  Left errors -> k errors
  Right _ -> Assert.fail "Expected failure"
