{-# LANGUAGE OverloadedStrings #-}

module GitSpec where

import Control.Exception (bracket)
import qualified Data.Text as T
import qualified Git
import qualified NixpkgsUpdate.Tools as Tools
import OurPrelude
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getCurrentDirectory, removeFile, setCurrentDirectory, withCurrentDirectory)
import qualified System.Environment as Env
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

main :: IO ()
main = hspec spec

runGit :: FilePath -> [String] -> IO ()
runGit dir args =
  runProcess_ $
    silently $
      setWorkingDir dir $
        proc Tools.git (["-c", "user.name=Test", "-c", "user.email=test@example.com"] ++ args)

readGit :: FilePath -> [String] -> IO Text
readGit dir args =
  T.strip . bytestringToText
    <$> readProcessInterleaved_ (setWorkingDir dir $ proc Tools.git args)

reflogCount :: FilePath -> IO Int
reflogCount dir = length . T.lines <$> readGit dir ["reflog", "--oneline"]

initTestRepo :: FilePath -> IO FilePath
initTestRepo tmpDir = do
  let upstreamDir = tmpDir </> "upstream"
      cacheDir = tmpDir </> "cache"
      repoDir = cacheDir </> "nixpkgs"
  createDirectoryIfMissing True upstreamDir
  createDirectoryIfMissing True cacheDir
  runGit upstreamDir ["init", "-b", "master"]
  writeFile (upstreamDir </> ".gitignore") "*.ignored\nignored-dir/\n"
  writeFile (upstreamDir </> "README.md") "initial\n"
  writeFile (upstreamDir </> "tracked.txt") "original\n"
  runGit upstreamDir ["add", ".gitignore", "README.md", "tracked.txt"]
  runGit upstreamDir ["commit", "-m", "initial commit"]
  runGit tmpDir ["clone", "--origin", "upstream", upstreamDir, repoDir]
  -- Touch FETCH_HEAD so fetchIfStale does not attempt network access
  writeFile (repoDir </> ".git" </> "FETCH_HEAD") ""
  return repoDir

withSavedEnv :: FilePath -> IO a -> IO a
withSavedEnv cacheDir action =
  bracket save restore (const action)
  where
    save = do
      origCwd <- getCurrentDirectory
      origCache <- Env.lookupEnv "XDG_CACHE_HOME"
      origNixPath <- Env.lookupEnv "NIX_PATH"
      Env.setEnv "XDG_CACHE_HOME" cacheDir
      return (origCwd, origCache, origNixPath)
    restore (origCwd, origCache, origNixPath) = do
      setCurrentDirectory origCwd
      maybe (Env.unsetEnv "XDG_CACHE_HOME") (Env.setEnv "XDG_CACHE_HOME") origCache
      maybe (Env.unsetEnv "NIX_PATH") (Env.setEnv "NIX_PATH") origNixPath

spec :: Spec
spec = do
  describe "hasCleanTrackedWorktreeAt" do
    it "returns True when HEAD is clean on master at upstream/master" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        withCurrentDirectory repoDir do
          Git.hasCleanTrackedWorktreeAt "master" `shouldReturn` True

    it "returns False when upstream/master advances ahead of master" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        let upstreamDir = tmpDir </> "upstream"
        writeFile (upstreamDir </> "README.md") "updated\n"
        runGit upstreamDir ["commit", "-am", "advance upstream"]
        runGit repoDir ["fetch", "upstream"]
        withCurrentDirectory repoDir do
          Git.hasCleanTrackedWorktreeAt "master" `shouldReturn` False

    it "returns False when HEAD is detached at upstream/master" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        runGit repoDir ["checkout", "--detach", "HEAD"]
        withCurrentDirectory repoDir do
          Git.hasCleanTrackedWorktreeAt "master" `shouldReturn` False

    it "returns False when another branch is checked out at the same commit" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        runGit repoDir ["checkout", "-b", "other-branch"]
        withCurrentDirectory repoDir do
          Git.hasCleanTrackedWorktreeAt "master" `shouldReturn` False

    it "returns False when the upstream branch does not exist" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        withCurrentDirectory repoDir do
          Git.hasCleanTrackedWorktreeAt "nonexistent-branch" `shouldReturn` False

    it "returns False when a tracked file has unstaged modifications at matching HEAD" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        writeFile (repoDir </> "README.md") "dirty\n"
        withCurrentDirectory repoDir do
          Git.hasCleanTrackedWorktreeAt "master" `shouldReturn` False

    it "returns False when a tracked file has staged changes at matching HEAD" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        writeFile (repoDir </> "README.md") "staged\n"
        runGit repoDir ["add", "README.md"]
        withCurrentDirectory repoDir do
          Git.hasCleanTrackedWorktreeAt "master" `shouldReturn` False

    it "returns False when a tracked file is deleted at matching HEAD" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        removeFile (repoDir </> "tracked.txt")
        withCurrentDirectory repoDir do
          Git.hasCleanTrackedWorktreeAt "master" `shouldReturn` False

  describe "setupNixpkgs" do
    it "skips redundant resets on a clean checkout at upstream/master" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        let workDir = tmpDir </> "worker"
        createDirectoryIfMissing True workDir
        beforeCount <- reflogCount repoDir
        withSavedEnv (tmpDir </> "cache") do
          setCurrentDirectory workDir
          Git.setupNixpkgs "test-user"
          reflogCount repoDir `shouldReturn` beforeCount
          readGit repoDir ["symbolic-ref", "--short", "HEAD"] `shouldReturn` "master"

    it "removes untracked, empty, and ignored entries at matching HEAD without redundant resets" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        let workDir = tmpDir </> "worker"
            untrackedFile = repoDir </> "stale-untracked"
            emptyDir = repoDir </> "stale-empty-dir"
            ignoredFile = repoDir </> "stale.ignored"
            ignoredDir = repoDir </> "ignored-dir"
            ignoredNested = ignoredDir </> "nested"
        createDirectoryIfMissing True workDir
        createDirectoryIfMissing True emptyDir
        createDirectoryIfMissing True ignoredDir
        writeFile untrackedFile "untracked"
        writeFile ignoredFile "ignored"
        writeFile ignoredNested "ignored-nested"
        beforeCount <- reflogCount repoDir
        withSavedEnv (tmpDir </> "cache") do
          setCurrentDirectory workDir
          Git.setupNixpkgs "test-user"
          doesFileExist untrackedFile `shouldReturn` False
          doesDirectoryExist emptyDir `shouldReturn` False
          doesFileExist ignoredFile `shouldReturn` False
          doesDirectoryExist ignoredDir `shouldReturn` False
          reflogCount repoDir `shouldReturn` beforeCount
          readGit repoDir ["status", "--porcelain", "--ignored"] `shouldReturn` ""

    it "resets dirty tracked files (modified, staged, deleted) on a matching-HEAD checkout" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        let workDir = tmpDir </> "worker"
            untrackedFile = repoDir </> "stale-untracked"
            ignoredFile = repoDir </> "stale.ignored"
        createDirectoryIfMissing True workDir
        -- Dirty tracked state while branch=master and HEAD==upstream/master
        writeFile (repoDir </> "README.md") "staged-change\n"
        runGit repoDir ["add", "README.md"]
        writeFile (repoDir </> "README.md") "unstaged-change\n"
        removeFile (repoDir </> "tracked.txt")
        writeFile untrackedFile "untracked"
        writeFile ignoredFile "ignored"
        withSavedEnv (tmpDir </> "cache") do
          setCurrentDirectory workDir
          Git.setupNixpkgs "test-user"
          readFile (repoDir </> "README.md") `shouldReturn` "initial\n"
          readFile (repoDir </> "tracked.txt") `shouldReturn` "original\n"
          doesFileExist untrackedFile `shouldReturn` False
          doesFileExist ignoredFile `shouldReturn` False
          readGit repoDir ["status", "--porcelain", "--ignored"] `shouldReturn` ""
          readGit repoDir ["symbolic-ref", "--short", "HEAD"] `shouldReturn` "master"

    it "resets to upstream/master when upstream/master advances" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        let upstreamDir = tmpDir </> "upstream"
            workDir = tmpDir </> "worker"
            sentinel = repoDir </> "untracked-sentinel"
        createDirectoryIfMissing True workDir
        writeFile (upstreamDir </> "README.md") "updated\n"
        runGit upstreamDir ["commit", "-am", "advance upstream"]
        runGit repoDir ["fetch", "upstream"]
        writeFile sentinel "remove"
        withSavedEnv (tmpDir </> "cache") do
          setCurrentDirectory workDir
          Git.setupNixpkgs "test-user"
          doesFileExist sentinel `shouldReturn` False
          readGit repoDir ["symbolic-ref", "--short", "HEAD"] `shouldReturn` "master"
          headOid <- readGit repoDir ["rev-parse", "HEAD"]
          upstreamOid <- readGit repoDir ["rev-parse", "upstream/master"]
          headOid `shouldBe` upstreamOid

    it "resets to master when HEAD is detached" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        let workDir = tmpDir </> "worker"
        createDirectoryIfMissing True workDir
        runGit repoDir ["checkout", "--detach", "HEAD"]
        withSavedEnv (tmpDir </> "cache") do
          setCurrentDirectory workDir
          Git.setupNixpkgs "test-user"
          readGit repoDir ["symbolic-ref", "--short", "HEAD"] `shouldReturn` "master"

    it "resets to master when another branch is checked out" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        let workDir = tmpDir </> "worker"
        createDirectoryIfMissing True workDir
        runGit repoDir ["checkout", "-b", "other-branch"]
        withSavedEnv (tmpDir </> "cache") do
          setCurrentDirectory workDir
          Git.setupNixpkgs "test-user"
          readGit repoDir ["symbolic-ref", "--short", "HEAD"] `shouldReturn` "master"
