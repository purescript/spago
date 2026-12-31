module Spago.Script.Source (ScriptSource, parseScript) where

import Control.Alternative (guard)
import Data.Array as Array
import Data.String as String
import Data.String.CodeUnits as SCU
import PureScript.CST (RecoveredParserResult(..), parseModule)
import PureScript.CST.Errors as CST.Errors
import PureScript.CST.Types as CST
import Registry.PackageName as PackageName
import Spago.Prelude
import Spago.Purs.EntryPoint as EntryPoint

type ScriptSource =
  { moduleName :: String
  , body :: String
  , includes :: Array String
  , dependencies :: Array PackageName
  }

parseScript :: String -> Either (Array String) ScriptSource
parseScript input = do
  let body = neutralizeShebang input
  { moduleName, headerLine } <- parseHeader body # lmap \err -> [ err ]

  let
    lines = String.split (String.Pattern "\n") body
    includeResult = parseIncludes headerLine lines
    fromResult = parsePackageImports lines
    errors = includeResult.errors <> checkMain moduleName body <> fromResult.errors

  if Array.null errors then Right
    { moduleName, body, includes: includeResult.values, dependencies: Array.nub fromResult.values }
  else Left errors

neutralizeShebang :: String -> String
neutralizeShebang source =
  fromMaybe source $ source # SCU.stripPrefix (String.Pattern "#!") <#> \rest -> "--#!" <> rest

parseHeader :: String -> Either String { moduleName :: String, headerLine :: Int }
parseHeader body = case parseModule body of
  ParseSucceeded mod -> fromModule mod
  ParseSucceededWithErrors mod _ -> fromModule mod
  ParseFailed err -> Left
    $ "line "
    <> show (err.position.line + 1)
    <> ", column "
    <> show (err.position.column + 1)
    <> ": "
    <> CST.Errors.printParseError err.error
  where
  fromModule :: ∀ e. CST.Module e -> Either String { moduleName :: String, headerLine :: Int }
  fromModule (CST.Module { header }) = case header of
    CST.ModuleHeader { name: CST.Name { name: CST.ModuleName moduleName }, keyword } ->
      Right { moduleName, headerLine: keyword.range.start.line }

checkMain :: String -> String -> Array String
checkMain moduleName body = case EntryPoint.hasMainExport body of
  EntryPoint.MainExported -> []
  EntryPoint.MainWrongType -> []
  EntryPoint.MainNotDeclared -> [ "Module " <> moduleName <> " does not declare `main`" ]
  EntryPoint.MainNotExported -> [ "Module " <> moduleName <> " does not export `main`" ]
  EntryPoint.ParseError err -> [ err ]

parseIncludes :: Int -> Array String -> { values :: Array String, errors :: Array String }
parseIncludes headerIndex lines =
  Array.mapWithIndex parseLine lines # foldl combine { values: [], errors: [] }
  where
  parseLine index line = case parseIncludeDirective line of
    Nothing -> { values: [], errors: [] }
    Just (Left err) -> { values: [], errors: [ lineError index err ] }
    Just (Right paths)
      | index < headerIndex -> { values: paths, errors: [] }
      | otherwise ->
          { values: []
          , errors: [ lineError index "`#include` must appear before the module header" ]
          }

  combine acc next = { values: acc.values <> next.values, errors: acc.errors <> next.errors }

parseIncludeDirective :: String -> Maybe (Either String (Array String))
parseIncludeDirective line = line
  # String.trim
  # SCU.stripPrefix (String.Pattern "--")
  <#> String.trim
  >>= SCU.stripPrefix (String.Pattern "#include:")
  <#> splitWhitespace
  <#> case _ of
    [] -> Left "empty `#include` directive"
    ps -> Right ps

splitWhitespace :: String -> Array String
splitWhitespace value = value
  # String.trim
  # String.replaceAll (String.Pattern "\t") (String.Replacement " ")
  # String.split (String.Pattern " ")
  # Array.filter (not String.null)

parsePackageImports :: Array String -> { values :: Array PackageName, errors :: Array String }
parsePackageImports lines =
  Array.mapWithIndex parseLine lines # foldl combine { values: [], errors: [] }
  where
  parseLine index line = case parsePackageImportDirective line of
    Nothing -> { values: [], errors: [] }
    Just (Left err) -> { values: [], errors: [ lineError index err ] }
    Just (Right packages) -> { values: packages, errors: [] }

  combine acc next = { values: acc.values <> next.values, errors: acc.errors <> next.errors }

parsePackageImportDirective :: String -> Maybe (Either String (Array PackageName))
parsePackageImportDirective line = do
  guard $ isImportLine trimmed
  index <- String.indexOf (String.Pattern "--") trimmed
  let commentText = String.trim $ SCU.drop (index + 2) trimmed
  names <- commentText # SCU.stripPrefix (String.Pattern "#from:")
  pure
    $ names
    # String.trim
    # String.split (String.Pattern ",")
    <#> String.trim
    # Array.filter (not String.null)
    # traverse parsePackageName
  where
  trimmed = String.trim line

parsePackageName :: String -> Either String PackageName
parsePackageName name = name # PackageName.parse # lmap \err ->
  "Invalid package name `" <> name <> "`: " <> err

isImportLine :: String -> Boolean
isImportLine line = fromMaybe false do
  rest <- SCU.stripPrefix (String.Pattern "import") line
  pure $ rest # (isPrefix (String.Pattern " ") || isPrefix (String.Pattern "\t"))

lineError :: Int -> String -> String
lineError index message = "line " <> show (index + 1) <> ": " <> message
