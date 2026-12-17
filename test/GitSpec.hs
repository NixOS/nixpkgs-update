{-# LANGUAGE OverloadedStrings #-}

module GitSpec where

import Control.Exception (bracket)
import qualified Data.Text as T
import qualified Git
import qualified NixpkgsUpdate.Tools as Tools
import OurPrelude
import System.Directory (createDirectoryIfMissing, doesFileExist, getCurrentDirectory, setCurrentDirectory, withCurrentDirectory)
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

initTestRepo :: FilePath -> IO FilePath
initTestRepo tmpDir = do
  let upstreamDir = tmpDir </> "upstream"
      cacheDir = tmpDir </> "cache"
      repoDir = cacheDir </> "nixpkgs"
  createDirectoryIfMissing True upstreamDir
  createDirectoryIfMissing True cacheDir
  runGit upstreamDir ["init", "-b", "master"]
  writeFile (upstreamDir </> "README.md") "initial\n"
  runGit upstreamDir ["add", "README.md"]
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
  describe "isAtUpstreamBranch" do
    it "returns True when HEAD is on master at upstream/master" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        withCurrentDirectory repoDir do
          Git.isAtUpstreamBranch "master" `shouldReturn` True

    it "returns False when upstream/master advances ahead of master" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        let upstreamDir = tmpDir </> "upstream"
        writeFile (upstreamDir </> "README.md") "updated\n"
        runGit upstreamDir ["commit", "-am", "advance upstream"]
        runGit repoDir ["fetch", "upstream"]
        withCurrentDirectory repoDir do
          Git.isAtUpstreamBranch "master" `shouldReturn` False

    it "returns False when HEAD is detached at upstream/master" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        runGit repoDir ["checkout", "--detach", "HEAD"]
        withCurrentDirectory repoDir do
          Git.isAtUpstreamBranch "master" `shouldReturn` False

    it "returns False when another branch is checked out at the same commit" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        runGit repoDir ["checkout", "-b", "other-branch"]
        withCurrentDirectory repoDir do
          Git.isAtUpstreamBranch "master" `shouldReturn` False

    it "returns False when the upstream branch does not exist" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        withCurrentDirectory repoDir do
          Git.isAtUpstreamBranch "nonexistent-branch" `shouldReturn` False

  describe "setupNixpkgs" do
    it "skips cleanAndResetTo when already on master at upstream/master" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
        repoDir <- initTestRepo tmpDir
        let workDir = tmpDir </> "worker"
            sentinel = repoDir </> "untracked-sentinel"
        createDirectoryIfMissing True workDir
        writeFile sentinel "keep"
        withSavedEnv (tmpDir </> "cache") do
          setCurrentDirectory workDir
          Git.setupNixpkgs "test-user"
          doesFileExist sentinel `shouldReturn` True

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
