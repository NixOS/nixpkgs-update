{-# LANGUAGE OverloadedStrings #-}

module UpdateSpec where

import Control.Exception (bracket)
import qualified Data.ByteString as BS
import Data.List (sort)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import qualified NixpkgsUpdate.Tools as Tools
import OurPrelude
import System.Directory
  ( createDirectoryIfMissing,
    doesDirectoryExist,
    getCurrentDirectory,
    listDirectory,
    removeFile,
    withCurrentDirectory,
  )
import qualified System.Environment as Env
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import qualified Update
import qualified Utils

main :: IO ()
main = hspec spec

-- Tests here will write their actual results to an actual*.md file next to the
-- expected one. If you are updating the PR description, run the test suite and
-- copy all the actuals over to expected. This can be viewed with `git diff`
-- then to ensure your changes look as expected.
spec :: Spec
spec = do
  describe "PR message" do
    -- Common mock options
    let options = Utils.Options False False "r-ryantm" "" False False False False mempty
    let updateEnv = Utils.UpdateEnv "foobar" "1.0" "1.1" (Just "https://update-site.com") options
    let metaDescription = "\"Foobar package description\""
    let metaHomepage = "\"https://foobar-homepage.com\""
    let metaChangelog = "\"https://foobar-homepage.com/changelog/v1.2.3\""
    let rewriteMsgs = ["Version Update", "Other Update"]
    let releaseUrl = "https://github.com/foobar/releases"
    let compareUrl = "https://github.com/foobar/compare"
    let resultCheckReport = "- Some other check"
    let commitHash = "af39cf77a0d42a4f6771043ec54221ed"
    let attrPath = "foobar"
    let maintainersCc = "@maintainer1"
    let resultPath = "/nix/store/some-hash-path"
    let opReport = "123 total rebuild path(s)"
    let cveRep = ""
    let cacheTestInstructions = ""
    let nixpkgsReviewMsg = "nixpkgs-review comment body"

    it "matches a simple mock example" do
      expected <- T.readFile "test_data/expected_pr_description_1.md"
      let actual = Update.prMessage updateEnv metaDescription metaHomepage metaChangelog rewriteMsgs releaseUrl compareUrl resultCheckReport commitHash attrPath maintainersCc resultPath opReport cveRep cacheTestInstructions nixpkgsReviewMsg
      T.writeFile "test_data/actual_pr_description_1.md" actual
      actual `shouldBe` expected

    it "does not include Nixpkgs review section when no review was done" do
      expected <- T.readFile "test_data/expected_pr_description_2.md"
      let nixpkgsReviewMsg' = ""
      let actual = Update.prMessage updateEnv metaDescription metaHomepage metaChangelog rewriteMsgs releaseUrl compareUrl resultCheckReport commitHash attrPath maintainersCc resultPath opReport cveRep cacheTestInstructions nixpkgsReviewMsg'
      T.writeFile "test_data/actual_pr_description_2.md" actual
      actual `shouldBe` expected

    it "escapes at-mentions" do
      expected <- T.readFile "test_data/expected_pr_description_3.md"
      let metaDescription' = "\"Package by @foo and @bar\""
      let actual = Update.prMessage updateEnv metaDescription' metaHomepage metaChangelog rewriteMsgs releaseUrl compareUrl resultCheckReport commitHash attrPath maintainersCc resultPath opReport cveRep cacheTestInstructions nixpkgsReviewMsg
      T.writeFile "test_data/actual_pr_description_3.md" actual
      actual `shouldBe` expected

  describe "withWorktree slot reuse" do
    let options = Utils.Options False False "r-ryantm" "" False False False False mempty
        mkUpdateEnv pkg = Utils.UpdateEnv pkg "1.0" "1.1" Nothing options

        gitCmd :: FilePath -> [String] -> IO (ExitCode, Text, Text)
        gitCmd dir args = do
          (code, out, stdErr) <- readProcess $ proc Tools.git ("-C" : dir : args)
          pure (code, bytestringToText out, bytestringToText stdErr)

        gitCmd_ :: FilePath -> [String] -> IO Text
        gitCmd_ dir args = do
          (code, out, stdErr) <- gitCmd dir args
          code `shouldBe` ExitSuccess
          unless (T.null stdErr || code == ExitSuccess) $ expectationFailure (T.unpack stdErr)
          pure out

        snapshotTree :: FilePath -> IO [(FilePath, BS.ByteString)]
        snapshotTree root = sort <$> go ""
          where
            go rel = do
              let cur = if null rel then root else root </> rel
              entries <- filter (/= ".git") <$> listDirectory cur
              fmap concat $
                forM entries $ \name -> do
                  let relPath = if null rel then name else rel </> name
                      absPath = root </> relPath
                  isDir <- doesDirectoryExist absPath
                  if isDir
                    then go relPath
                    else do
                      bytes <- BS.readFile absPath
                      pure [(relPath, bytes)]

        withCacheDir :: FilePath -> IO a -> IO a
        withCacheDir dir =
          bracket
            (Env.lookupEnv "CACHE_DIRECTORY" <* Env.setEnv "CACHE_DIRECTORY" dir)
            (maybe (Env.unsetEnv "CACHE_DIRECTORY") (Env.setEnv "CACHE_DIRECTORY"))
            . const

        assertEquivalentToFresh :: FilePath -> FilePath -> Text -> IO ()
        assertEquivalentToFresh reusedDir freshDir expectedSha = do
          reusedTree <- snapshotTree reusedDir
          freshTree <- snapshotTree freshDir
          reusedTree `shouldBe` freshTree

          reusedStatus <- gitCmd_ reusedDir ["status", "--porcelain=v1", "--ignored"]
          freshStatus <- gitCmd_ freshDir ["status", "--porcelain=v1", "--ignored"]
          reusedStatus `shouldBe` ""
          reusedStatus `shouldBe` freshStatus

          reusedLsFiles <- gitCmd_ reusedDir ["ls-files", "-v"]
          freshLsFiles <- gitCmd_ freshDir ["ls-files", "-v"]
          reusedLsFiles `shouldBe` freshLsFiles

          (reusedSparseCode, _, _) <- gitCmd reusedDir ["sparse-checkout", "list"]
          (freshSparseCode, _, _) <- gitCmd freshDir ["sparse-checkout", "list"]
          reusedSparseCode `shouldSatisfy` (/= ExitSuccess)
          reusedSparseCode `shouldBe` freshSparseCode

          reusedHead <- T.strip <$> gitCmd_ reusedDir ["rev-parse", "HEAD"]
          freshHead <- T.strip <$> gitCmd_ freshDir ["rev-parse", "HEAD"]
          reusedHead `shouldBe` expectedSha
          reusedHead `shouldBe` freshHead

          reusedDiff <- gitCmd_ reusedDir ["diff"]
          reusedCachedDiff <- gitCmd_ reusedDir ["diff", "--cached"]
          reusedDiff `shouldBe` ""
          reusedCachedDiff `shouldBe` ""

        initFixtureRepo :: FilePath -> IO (FilePath, FilePath, Text)
        initFixtureRepo tmp = do
          let repoDir = tmp </> "repo"
              freshDir = tmp </> "fresh-slot"
          createDirectoryIfMissing True (repoDir </> "a")
          createDirectoryIfMissing True (repoDir </> "b" </> "nested")
          _ <- gitCmd_ repoDir ["init", "-b", "main"]
          _ <- gitCmd_ repoDir ["config", "user.email", "test@example.com"]
          _ <- gitCmd_ repoDir ["config", "user.name", "Test User"]
          T.writeFile (repoDir </> ".gitignore") "*.ignored\n"
          T.writeFile (repoDir </> "a" </> "f1.txt") "f1-orig\n"
          T.writeFile (repoDir </> "a" </> "f2.txt") "f2-orig\n"
          T.writeFile (repoDir </> "a" </> "f3.txt") "f3-orig\n"
          T.writeFile (repoDir </> "a" </> "f4.txt") "f4-orig\n"
          T.writeFile (repoDir </> "b" </> "nested" </> "f5.txt") "f5-orig\n"
          _ <- gitCmd_ repoDir ["add", "."]
          _ <- gitCmd_ repoDir ["commit", "-m", "initial fixture"]
          baseSha <- T.strip <$> gitCmd_ repoDir ["rev-parse", "HEAD"]
          _ <- gitCmd_ repoDir ["worktree", "add", "--detach", freshDir, T.unpack baseSha]
          pure (repoDir, freshDir, baseSha)

    it "matches a fresh worktree after sparse-checkout, index flags, tracked, ignored, and untracked leftovers" do
      withSystemTempDirectory "nixpkgs-update-worktree-equiv" $ \tmp -> do
        let cacheDir = tmp </> "cache"
        (repoDir, freshDir, baseSha) <- initFixtureRepo tmp
        withCacheDir cacheDir $
          withCurrentDirectory repoDir $ do
            -- Populate slot-0 on the first run.
            slot0 <- Update.withWorktree baseSha "pkg-seed" (mkUpdateEnv "pkg-seed") getCurrentDirectory

            -- Phase 1: seed sparse-checkout, assume-unchanged, tracked, ignored, and untracked leftovers.
            _ <- gitCmd_ slot0 ["sparse-checkout", "set", "a"]
            _ <- gitCmd_ slot0 ["update-index", "--assume-unchanged", "a/f1.txt"]
            T.writeFile (slot0 </> "a" </> "f1.txt") "f1-XXXX\n"
            -- Tracked staged + unstaged edit, deleted tracked file, intent-to-add file.
            T.writeFile (slot0 </> "a" </> "f3.txt") "f3-staged\n"
            _ <- gitCmd_ slot0 ["add", "a/f3.txt"]
            T.writeFile (slot0 </> "a" </> "f3.txt") "f3-unstaged\n"
            removeFile (slot0 </> "a" </> "f4.txt")
            T.writeFile (slot0 </> "intent.txt") "intent-to-add\n"
            _ <- gitCmd_ slot0 ["add", "-N", "intent.txt"]
            -- Ignored leftover.
            T.writeFile (slot0 </> "build.ignored") "ignored-output\n"
            -- Untracked leftovers, nested git repo, and untracked file colliding with sparse-excluded path.
            T.writeFile (slot0 </> "untracked.txt") "untracked\n"
            createDirectoryIfMissing True (slot0 </> "untracked-dir")
            T.writeFile (slot0 </> "untracked-dir" </> "nested.txt") "nested\n"
            createDirectoryIfMissing True (slot0 </> "nested-repo")
            _ <- gitCmd_ (slot0 </> "nested-repo") ["init", "-b", "main"]
            T.writeFile (slot0 </> "nested-repo" </> "inner.txt") "inner\n"
            createDirectoryIfMissing True (slot0 </> "b" </> "nested")
            T.writeFile (slot0 </> "b" </> "nested" </> "f5.txt") "colliding-untracked\n"

            -- Confirm sparse-checkout and assume-unchanged were actually seeded before reuse.
            (seededSparseCode, _, _) <- gitCmd slot0 ["sparse-checkout", "list"]
            seededSparseCode `shouldBe` ExitSuccess
            seededLs1 <- gitCmd_ slot0 ["ls-files", "-v"]
            seededLs1 `shouldSatisfy` T.isInfixOf "h a/f1.txt"

            -- Reuse slot-0 and verify exact equivalence to freshDir.
            reused1 <- Update.withWorktree baseSha "pkg-reuse-1" (mkUpdateEnv "pkg-reuse-1") $ do
              cur <- getCurrentDirectory
              cur `shouldBe` slot0
              assertEquivalentToFresh cur freshDir baseSha
              pure cur
            reused1 `shouldBe` slot0

            -- Phase 2: seed standalone --skip-worktree and --assume-unchanged (without sparse-checkout).
            _ <- gitCmd_ slot0 ["update-index", "--assume-unchanged", "a/f1.txt"]
            T.writeFile (slot0 </> "a" </> "f1.txt") "f1-corrupted\n"
            _ <- gitCmd_ slot0 ["update-index", "--skip-worktree", "a/f2.txt"]
            T.writeFile (slot0 </> "a" </> "f2.txt") "f2-corrupted\n"
            _ <- gitCmd_ slot0 ["update-index", "--skip-worktree", "b/nested/f5.txt"]
            removeFile (slot0 </> "b" </> "nested" </> "f5.txt")

            seededLs2 <- gitCmd_ slot0 ["ls-files", "-v"]
            seededLs2 `shouldSatisfy` T.isInfixOf "h a/f1.txt"
            seededLs2 `shouldSatisfy` T.isInfixOf "S a/f2.txt"
            seededLs2 `shouldSatisfy` T.isInfixOf "S b/nested/f5.txt"

            -- Reuse slot-0 again and verify exact equivalence to freshDir.
            reused2 <- Update.withWorktree baseSha "pkg-reuse-2" (mkUpdateEnv "pkg-reuse-2") $ do
              cur <- getCurrentDirectory
              cur `shouldBe` slot0
              assertEquivalentToFresh cur freshDir baseSha
              pure cur
            reused2 `shouldBe` slot0
