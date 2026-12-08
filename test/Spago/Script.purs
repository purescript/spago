module Test.Spago.Script where

import Test.Prelude

import Data.Array as Array
import Data.String as String
import Node.FS.Sync as FS.Sync
import Spago.FS as FS
import Spago.Path as Path
import Spago.Paths as Paths
import Test.Spec (Spec)
import Test.Spec as Spec
import Test.Spec.Assertions as Assert
import Test.Spec.Assertions (shouldReturn)

spec :: CommandLocks -> Spec Unit
spec locks = Spec.parallel $ Spec.around (withBuildLock locks) do
  Spec.describe "script" do

    Spec.it "runs a file without a workspace" \{ spago, fixture, testCwd } -> do
      FS.copyTree { src: fixture "script/hello", dst: testCwd </> "." }
      spago [ "script", "Hello.purs" ] >>= shouldBeSuccessOutput (fixture "script/hello-output.txt")

      scratchDir <- findScratchDir (testCwd </> "Hello.purs")
      case scratchDir of
        Nothing -> Assert.fail "Could not find the script scratch workspace"
        Just dir -> do
          FS.exists (dir </> "spago.yaml") `shouldReturn` false
          FS.exists (dir </> "spago.lock") `shouldReturn` false
          bundles <- FS.ls (dir </> "bundles")
          Array.length bundles `shouldEqual` 1

findScratchDir :: LocalPath -> Aff (Maybe GlobalPath)
findScratchDir scriptPath = do
  canonical <- liftEffect $ FS.Sync.realpath $ Path.toRaw $ Path.toGlobal scriptPath
  let base = Paths.globalCachePath </> "script"
  baseExists <- FS.exists base
  if not baseExists then pure Nothing
  else do
    entries <- FS.ls base
    matches <- for entries \name -> do
      let dir = base </> name
      metaExists <- FS.exists (dir </> "script-meta.json")
      if not metaExists then pure Nothing
      else do
        meta <- FS.readTextFile (dir </> "script-meta.json")
        pure $
          if String.contains (String.Pattern canonical) meta then Just dir else Nothing
    pure $ Array.head $ Array.mapMaybe identity matches
