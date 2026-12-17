{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Outpaths
  ( currentOutpathSet,
    currentOutpathSetUncached,
    ResultLine,
    dummyOutpathSetBefore,
    dummyOutpathSetAfter,
    packageRebuilds,
    numPackageRebuilds,
    outpathReport,
    parseResults,
    lookupOutPathByRev,
  )
where

import Data.List (sort)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.IO as T
import qualified Data.Vector as V
import qualified Git
import OurPrelude
import qualified System.Directory
import qualified System.Posix.Files as F
import qualified Utils

outPathsExpr :: Text
outPathsExpr =
  [interpolate|
{ checkMeta
, path ? ./.
}:
let
  lib = import (path + "/lib");
  hydraJobs = import (path + "/pkgs/top-level/release.nix")
    # Compromise: accuracy vs. resources needed for evaluation.
    # we only evaluate one architecture per OS as we most likely catch all
    # mass-rebuilds this way.
    {
      supportedSystems = [
        "x86_64-linux"
     ];

      nixpkgsArgs = {
        config = {
          allowUnfree = true;
          allowInsecurePredicate = x: true;
          checkMeta = checkMeta;

          handleEvalIssue = reason: errormsg:
            let
              fatalErrors = [
                "unknown-meta" "broken-outputs"
              ];
            in if builtins.elem reason fatalErrors
              then abort errormsg
              else true;

          inHydra = true;
        };
      };
    };
  nixosJobs = import (path + "/nixos/release.nix") {
    supportedSystems = [ "x86_64-linux" ];
  };
  recurseIntoAttrs = attrs: attrs // { recurseForDerivations = true; };

  # hydraJobs leaves recurseForDerivations as empty attrmaps;
  # that would break nix-env and we also need to recurse everywhere.
  tweak = lib.mapAttrs
    (name: val:
      if name == "recurseForDerivations" then true
      else if lib.isAttrs val && val.type or null != "derivation"
              then recurseIntoAttrs (tweak val)
      else val
    );

  # Some of these contain explicit references to platform(s) we want to avoid;
  # some even (transitively) depend on ~/.nixpkgs/config.nix (!)
  blacklist = [
    "tarball" "metrics" "manual"
    "darwin-tested" "unstable" "stdenvBootstrapTools"
    "moduleSystem" "lib-tests" # these just confuse the output
  ];

in
  tweak (
    (builtins.removeAttrs hydraJobs blacklist)
    // {
      nixosTests.simple-container = nixosJobs.tests.simple-container;
      nixosTests.simple-vm = nixosJobs.tests.simple-vm;
    }
  )
|]

outPath :: (MonadIO m) => ExceptT Text m Text
outPath = do
  cacheDir <- liftIO $ Utils.outpathCacheDir
  let outpathFile = (cacheDir </> "outpaths.nix")
  liftIO $ T.writeFile outpathFile outPathsExpr
  liftIO $ putStrLn "[outpaths] eval start"
  currentDir <- liftIO $ System.Directory.getCurrentDirectory
  result <-
    ourReadProcessInterleaved_ $
      proc
        "nix-env"
        [ "-f",
          outpathFile,
          "-qaP",
          "--no-name",
          "--out-path",
          "--arg",
          "path",
          currentDir,
          "--arg",
          "checkMeta",
          "true",
          "--show-trace"
        ]
  liftIO $ putStrLn "[outpaths] eval end"
  pure result

-- The updater compares the entire output column. Keeping its separators
-- preserves output names, order and paths without parsing individual outputs.
data ResultLine = ResultLine
  { package :: !Text,
    architecture :: !Text,
    outpaths :: !Text
  }
  deriving (Eq, Ord, Show)

currentOutpathSet :: (MonadIO m) => ExceptT Text m (Set ResultLine)
currentOutpathSet = do
  rev <- Git.headRev
  mayOp <- lift $ lookupOutPathByRev rev
  op <- case mayOp of
    Just paths -> pure paths
    Nothing -> do
      paths <- outPath
      dir <- Utils.outpathCacheDir
      let file = dir <> "/" <> T.unpack rev
      liftIO $ T.writeFile file paths
      pure paths
  pure (parseResults op)

currentOutpathSetUncached :: (MonadIO m) => ExceptT Text m (Set ResultLine)
currentOutpathSetUncached = parseResults <$> outPath

lookupOutPathByRev :: (MonadIO m) => Text -> m (Maybe Text)
lookupOutPathByRev rev = do
  dir <- Utils.outpathCacheDir
  let file = dir <> "/" <> T.unpack rev
  fileExists <- liftIO $ F.fileExist file
  case fileExists of
    False -> return Nothing
    -- Finish decoding in the process locale before running any rewrite.
    True -> Just <$> liftIO (T.readFile file)

dummyOutpathSetBefore :: Text -> Set ResultLine
dummyOutpathSetBefore attrPath = S.singleton (ResultLine attrPath "x86-64" "attrPath=fakepath")

dummyOutpathSetAfter :: Text -> Set ResultLine
dummyOutpathSetAfter attrPath = S.singleton (ResultLine attrPath "x86-64" "attrPath=fakepath-edited")

-- Match the existing nix-env parser even on irregular cache entries.
-- Only a literal space ends the attribute. Padding can include other
-- whitespace, and a final newline introduces an empty record.
parseResults :: Text -> Set ResultLine
parseResults = S.fromList . rows
  where
    rows input =
      let (attr, padded) = T.break (== ' ') input
          (prefix, arch) = T.breakOnEnd "." attr
          (paths, rest) = T.break (== '\n') (T.stripStart padded)
          row = ResultLine (T.dropWhileEnd (== '.') prefix) arch paths
       in row : case T.uncons rest of
            Nothing -> []
            Just (_, more) -> rows more

packageRebuilds :: Set ResultLine -> Vector Text
packageRebuilds = S.toList >>> fmap package >>> sort >>> V.fromList >>> V.uniq

numPackageRebuilds :: Set ResultLine -> Int
numPackageRebuilds diff = V.length $ packageRebuilds diff

outpathReport :: Set ResultLine -> Text
outpathReport diff =
  let pkg = tshow $ V.length $ packageRebuilds diff
      firstFifty = T.unlines $ V.toList $ V.take 50 $ packageRebuilds diff
      numPaths = tshow $ S.size diff
   in [interpolate|
        $numPaths total rebuild path(s)

        $pkg package rebuild(s)

        First fifty rebuilds by attrpath
        $firstFifty
      |]
