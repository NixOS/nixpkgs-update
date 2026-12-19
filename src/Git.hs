{-# LANGUAGE OverloadedStrings #-}

module Git
  ( findAutoUpdateBranchMessage,
    mergeBase,
    cleanAndResetTo,
    commit,
    deleteBranchesEverywhere,
    delete1,
    diff,
    diffFileNames,
    fetch,
    fetchIfStale,
    headRev,
    push,
    nixpkgsDir,
    setupNixpkgs,
    Git.show,
    worktreeAdd,
    worktreeCheckout,
    worktreeDetach,
    worktreeClean,
    worktreePrune,
    worktreeResetState,
    worktreeRemove,
    makeWritableAndRemove,
  )
where

import Control.Concurrent
import Control.Exception
import Data.Bits ((.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Data.Time.Clock (addUTCTime, getCurrentTime)
import qualified Data.Vector as V
import qualified NixpkgsUpdate.Tools as Tools
import OurPrelude hiding (throw)
import System.Directory (doesDirectoryExist, doesFileExist, getCurrentDirectory, getModificationTime, listDirectory, removePathForcibly, setCurrentDirectory)
import System.Environment.XDG.BaseDir (getUserCacheDir)
import System.Exit ()
import System.IO.Error (tryIOError)
import System.Posix.Env (setEnv)
import System.Posix.Files (fileMode, getSymbolicLinkStatus, isDirectory, isSymbolicLink, ownerModes, ownerWriteMode, setFileMode)
import Utils (Options (..), UpdateEnv (..), branchName, branchPrefix)

procGit :: [String] -> ProcessConfig () () ()
procGit = proc Tools.git

clean :: ProcessConfig () () ()
clean = silently $ procGit ["clean", "-fdx"]

worktreeAdd :: FilePath -> Text -> UpdateEnv -> IO ()
worktreeAdd path commitish updateEnv =
  runProcessNoIndexIssue_IO $ silently $ procGit ["worktree", "add", "-b", T.unpack (branchName updateEnv), path, T.unpack commitish]

worktreeCheckout :: FilePath -> Text -> Text -> IO ()
worktreeCheckout path branch commitish =
  runProcessNoIndexIssue_IO $ silently $ procGit ["-C", path, "checkout", "-f", "-B", T.unpack branch, T.unpack commitish]

worktreeDetach :: FilePath -> Text -> IO ()
worktreeDetach path commitish =
  runProcessNoIndexIssue_IO $ silently $ procGit ["-C", path, "checkout", "-f", "--detach", T.unpack commitish]

worktreeClean :: FilePath -> IO ()
worktreeClean path =
  runProcessNoIndexIssue_IO $ silently $ procGit ["-C", path, "clean", "-ffdx"]

worktreePrune :: IO ()
worktreePrune =
  runProcessNoIndexIssue_IO $ silently $ procGit ["worktree", "prune"]

worktreeResetState :: FilePath -> IO ()
worktreeResetState path = do
  (scCode, scOut, _) <- readProcess $ procGit ["-C", path, "config", "--bool", "--get", "core.sparseCheckout"]
  when (scCode == ExitSuccess && T.strip (bytestringToText scOut) == "true") $
    runProcessNoIndexIssue_IO $
      silently $
        procGit ["-C", path, "sparse-checkout", "disable"]
  lsOut <- readProcessStdoutNoIndexIssue_IO $ procGit ["-C", path, "ls-files", "-v", "-z"]
  let entries = filter (not . BS.null) $ BS.split 0 (BSL.toStrict lsOut)
      extractFlagged predTag =
        [ BS.drop 2 entry
        | entry <- entries,
          BS.length entry >= 2,
          BS.index entry 1 == 0x20,
          predTag (BS.index entry 0)
        ]
      assumeUnchanged = extractFlagged (\b -> b >= 0x61 && b <= 0x7a)
      skipWorktree = extractFlagged (\b -> b == 0x53 || b == 0x73)
      clearFlag flag paths =
        unless (null paths) $
          let input = BSL.fromStrict (BS.intercalate "\0" paths <> "\0")
           in runProcessNoIndexIssue_IO $
                setStdin (byteStringInput input) $
                  procGit ["-C", path, "update-index", flag, "-z", "--stdin"]
  clearFlag "--no-assume-unchanged" assumeUnchanged
  clearFlag "--no-skip-worktree" skipWorktree

worktreeRemove :: FilePath -> IO ()
worktreeRemove path = do
  exist <- doesDirectoryExist path
  if exist
    then runProcessNoIndexIssue_IO $ silently $ procGit ["worktree", "remove", "--force", path]
    else return ()

makeWritableAndRemove :: FilePath -> IO ()
makeWritableAndRemove path = do
  mStatus <- tryIOError (getSymbolicLinkStatus path)
  case mStatus of
    Left _ -> pure ()
    Right _ -> do
      makeTreeWritable path
      removePathForcibly path
  where
    makeTreeWritable :: FilePath -> IO ()
    makeTreeWritable p = do
      mSt <- tryIOError (getSymbolicLinkStatus p)
      case mSt of
        Left _ -> pure ()
        Right st
          | isSymbolicLink st -> pure ()
          | isDirectory st -> do
              _ <- tryIOError $ setFileMode p (fileMode st .|. ownerModes)
              mEntries <- tryIOError (listDirectory p)
              case mEntries of
                Left _ -> pure ()
                Right entries -> mapM_ (makeTreeWritable . (p </>)) entries
          | otherwise -> do
              _ <- tryIOError $ setFileMode p (fileMode st .|. ownerWriteMode)
              pure ()

checkout :: Text -> Text -> ProcessConfig () () ()
checkout branch target =
  silently $ procGit ["checkout", "-B", T.unpack branch, T.unpack target]

reset :: Text -> ProcessConfig () () ()
reset target = silently $ procGit ["reset", "--hard", T.unpack target]

delete1 :: Text -> IO ()
delete1 bName = ignoreExitCodeException $ runProcessNoIndexIssue_IO (delete1' bName)

delete1' :: Text -> ProcessConfig () () ()
delete1' branch = delete [branch]

delete :: [Text] -> ProcessConfig () () ()
delete branches = silently $ procGit (["branch", "-D"] ++ fmap T.unpack branches)

deleteOrigin :: [Text] -> ProcessConfig () () ()
deleteOrigin branches =
  silently $ procGit (["push", "origin", "--delete"] ++ fmap T.unpack branches)

cleanAndResetTo :: (MonadIO m) => Text -> ExceptT Text m ()
cleanAndResetTo branch =
  let target = "upstream/" <> branch
   in do
        runProcessNoIndexIssue_ $ silently $ procGit ["reset", "--hard"]
        runProcessNoIndexIssue_ clean
        runProcessNoIndexIssue_ $ checkout branch target
        runProcessNoIndexIssue_ $ reset target
        runProcessNoIndexIssue_ clean

show :: (MonadIO m) => Text -> Text -> ExceptT Text m Text
show branch file =
  readProcessInterleavedNoIndexIssue_ $ silently $ procGit ["show", T.unpack ("remotes/upstream/" <> branch <> ":" <> file)]

diff :: (MonadIO m) => Text -> ExceptT Text m Text
diff branch = readProcessInterleavedNoIndexIssue_ $ procGit ["diff", T.unpack branch]

diffFileNames :: (MonadIO m) => Text -> ExceptT Text m [Text]
diffFileNames branch =
  readProcessInterleavedNoIndexIssue_ (procGit ["diff", T.unpack branch, "--name-only"])
    & fmapRT T.lines

staleFetchHead :: (MonadIO m) => m Bool
staleFetchHead =
  liftIO $ do
    nixpkgsGit <- getUserCacheDir "nixpkgs"
    let fetchHead = nixpkgsGit <> "/.git/FETCH_HEAD"
    oneHourAgo <- addUTCTime (fromInteger $ -60 * 60) <$> getCurrentTime
    e <- tryIOError $ getModificationTime fetchHead
    if isLeft e
      then do
        return True
      else do
        fetchedLast <- getModificationTime fetchHead
        return (fetchedLast < oneHourAgo)

fetchIfStale :: (MonadIO m) => ExceptT Text m ()
fetchIfStale = whenM staleFetchHead fetch

fetch :: (MonadIO m) => ExceptT Text m ()
fetch =
  runProcessNoIndexIssue_ $
    silently $
      procGit ["fetch", "-q", "--prune", "--multiple", "upstream", "origin"]

push :: (MonadIO m) => UpdateEnv -> ExceptT Text m ()
push updateEnv =
  runProcessNoIndexIssue_
    ( procGit
        ( [ "push",
            "--force",
            "--set-upstream",
            "origin",
            T.unpack (branchName updateEnv)
          ]
            ++ ["--dry-run" | not (doPR (options updateEnv))]
        )
    )

nixpkgsDir :: IO FilePath
nixpkgsDir = do
  inNixpkgs <- inNixpkgsRepo
  if inNixpkgs
    then getCurrentDirectory
    else getUserCacheDir "nixpkgs"

-- Setup a Nixpkgs clone in $XDG_CACHE_DIR/nixpkgs
-- Since we are going to have to fetch, git reset, clean, and commit, we setup a
-- cache dir to avoid destroying any uncommitted work the user may have in PWD.
setupNixpkgs :: Text -> IO ()
setupNixpkgs ghUser = do
  fp <- nixpkgsDir
  exists <- doesDirectoryExist fp
  unless exists $ do
    procGit ["clone", "--origin", "upstream", "https://github.com/NixOS/nixpkgs.git", fp]
      & runProcess_
    setCurrentDirectory fp
    procGit ["remote", "add", "origin", "https://github.com/" <> T.unpack ghUser <> "/nixpkgs.git"]
      -- requires that user has forked nixpkgs
      & runProcess_
  inNixpkgs <- inNixpkgsRepo
  unless inNixpkgs do
    setCurrentDirectory fp
    _ <- runExceptT fetchIfStale
    _ <- runExceptT $ cleanAndResetTo "master"
    return ()
  System.Posix.Env.setEnv "NIX_PATH" ("nixpkgs=" <> fp) True

mergeBase :: IO Text
mergeBase = do
  readProcessInterleavedNoIndexIssue_IO
    (procGit ["merge-base", "upstream/master", "upstream/staging"])
    & fmap T.strip

-- Return Nothing if a remote branch for this package doesn't exist. If a
-- branch does exist, return a Just of its last commit message.
findAutoUpdateBranchMessage :: (MonadIO m) => Text -> ExceptT Text m (Maybe Text)
findAutoUpdateBranchMessage pName = do
  remoteBranches <-
    readProcessInterleavedNoIndexIssue_ (procGit ["branch", "--remote", "--format=%(refname:short) %(subject)"])
      & fmapRT (T.lines >>> fmap (T.strip >>> T.breakOn " "))
  return $
    lookup ("origin/" <> branchPrefix <> pName) remoteBranches
      & fmap (T.drop 1)

inNixpkgsRepo :: IO Bool
inNixpkgsRepo = do
  currentDir <- getCurrentDirectory
  doesFileExist (currentDir <> "/nixos/release.nix")

commit :: (MonadIO m) => Text -> ExceptT Text m ()
commit ref =
  runProcessNoIndexIssue_ (procGit ["commit", "-am", T.unpack ref])

headRev :: (MonadIO m) => ExceptT Text m Text
headRev = T.strip <$> readProcessInterleavedNoIndexIssue_ (procGit ["rev-parse", "HEAD"])

deleteBranchesEverywhere :: Vector Text -> IO ()
deleteBranchesEverywhere branches = do
  let branchList = V.toList $ branches
  if null branchList
    then return ()
    else do
      result <- runExceptT $ runProcessNoIndexIssue_ (delete branchList)
      case result of
        Left error1 -> T.putStrLn $ tshow error1
        Right success1 -> T.putStrLn $ tshow success1
      result2 <- runExceptT $ runProcessNoIndexIssue_ (deleteOrigin branchList)
      case result2 of
        Left error2 -> T.putStrLn $ tshow error2
        Right success2 -> T.putStrLn $ tshow success2

runProcessNoIndexIssue_IO ::
  ProcessConfig () () () -> IO ()
runProcessNoIndexIssue_IO config = void $ readProcessStdoutNoIndexIssue_IO config

readProcessStdoutNoIndexIssue_IO ::
  ProcessConfig () () () -> IO BSL.ByteString
readProcessStdoutNoIndexIssue_IO config = go
  where
    go = do
      (code, out, e) <- readProcess config
      case code of
        ExitFailure 128
          | "index.lock" `BS.isInfixOf` BSL.toStrict e -> do
              threadDelay 100000
              go
        ExitSuccess -> return out
        ExitFailure _ -> throw $ ExitCodeException code config out e

runProcessNoIndexIssue_ ::
  (MonadIO m) => ProcessConfig () () () -> ExceptT Text m ()
runProcessNoIndexIssue_ config = tryIOTextET go
  where
    go = do
      (code, out, e) <- readProcess config
      case code of
        ExitFailure 128
          | "index.lock" `BS.isInfixOf` BSL.toStrict e -> do
              threadDelay 100000
              go
        ExitSuccess -> return ()
        ExitFailure _ -> throw $ ExitCodeException code config out e

readProcessInterleavedNoIndexIssue_ ::
  (MonadIO m) => ProcessConfig () () () -> ExceptT Text m Text
readProcessInterleavedNoIndexIssue_ config = tryIOTextET go
  where
    go = do
      (code, out) <- readProcessInterleaved config
      case code of
        ExitFailure 128
          | "index.lock" `BS.isInfixOf` BSL.toStrict out -> do
              threadDelay 100000
              go
        ExitSuccess -> return $ bytestringToText out
        ExitFailure _ -> throw $ ExitCodeException code config out out

readProcessInterleavedNoIndexIssue_IO ::
  ProcessConfig () () () -> IO Text
readProcessInterleavedNoIndexIssue_IO config = go
  where
    go = do
      (code, out) <- readProcessInterleaved config
      case code of
        ExitFailure 128
          | "index.lock" `BS.isInfixOf` BSL.toStrict out -> do
              threadDelay 100000
              go
        ExitSuccess -> return $ bytestringToText out
        ExitFailure _ -> throw $ ExitCodeException code config out out
