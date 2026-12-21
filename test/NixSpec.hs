{-# LANGUAGE OverloadedStrings #-}

module NixSpec where

import Control.Monad.Except (runExceptT)
import Control.Monad.State.Strict (runState, state)
import qualified Data.List as List
import qualified Data.Text as T
import qualified Nix
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName)
import Test.Hspec
import qualified Utils

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "build validation" do
    let rejection name = "error: Refusing to evaluate package '" <> name <> "' because it is not available on the requested hostPlatform:\n"
        failed output = (ExitFailure 1, output)
        success = (ExitSuccess, "")
        simulate policy responses =
          let runCmd cmd args = state $ \case
                (response : rest, calls) -> (response, (rest, calls ++ [(takeFileName cmd, args)]))
                ([], _) -> error "unexpected command"
              (result, (_, commands)) = runState (runExceptT (Nix.buildWith runCmd policy "pkg")) (responses, [])
           in (result, commands)
        relaxed = maybe False (List.isInfixOf "allowUnsupportedSystem = true") . lookupArg "config" . snd

    it "retries ghost-complete before truncating the evaluation error or fetching logs" do
      let output = rejection "ghost-complete-0.19.1" <> T.replicate 32 "  platform advice\n"
          (result, commands) = simulate Nix.RetryUnsupported [failed output, success]
      result `shouldBe` Right Nix.BuiltWithAllowUnsupportedSystem
      map relaxed commands `shouldBe` [False, True]
      map fst commands `shouldBe` ["nix-build", "nix-build"]

    it "also retries a short softnet platform rejection" do
      fst (simulate Nix.RetryUnsupported [failed (rejection "softnet-0.26.0"), success])
        `shouldBe` Right Nix.BuiltWithAllowUnsupportedSystem

    it "ignores a matching diagnostic on success" do
      fst (simulate Nix.RetryUnsupported [(ExitSuccess, rejection "pkg")])
        `shouldBe` Right Nix.BuiltNormally

    it "never retries based on a stale build log" do
      let (result, commands) = simulate Nix.RetryUnsupported [failed "compile error", (ExitSuccess, rejection "old")]
      result `shouldBe` Left ("nix build failed.\n" <> rejection "old" <> " ")
      map relaxed commands `shouldBe` [False, False]

    it "keeps non-update builds strict" do
      let (result, commands) = simulate Nix.StrictBuild [failed (rejection "pkg"), failed "no log"]
      result `shouldBe` Left ("nix build failed.\n" <> rejection "pkg" <> " ")
      map relaxed commands `shouldBe` [False, False]

    it "stops after one retry and reports the last 30 lines if log lookup fails" do
      let output = rejection "pkg" <> T.replicate 30 "failure\n"
          (result, commands) = simulate Nix.RetryUnsupported [failed output, failed output, failed "no log"]
      result `shouldBe` Left ("nix build failed.\n" <> T.replicate 30 "failure\n" <> " ")
      map relaxed commands `shouldBe` [False, True, True]
      map fst commands `shouldBe` ["nix-build", "nix-build", "nix"]

  describe "unsupported hostPlatform failures" do
    it "detects Nix's metadata platform rejection" do
      let failure =
            T.unlines
              [ "error:",
                "       ... while evaluating the attribute 'drvPath'",
                "",
                "       error: Package 'tart-2.29.0' in /nix/store/source/pkgs/by-name/ta/tart/package.nix:123 is not available on the requested hostPlatform:",
                "         hostPlatform.config = \"x86_64-unknown-linux-gnu\";",
                "         package.meta.platforms = [ \"aarch64-darwin\" \"x86_64-darwin\" ];"
              ]

      Nix.isUnsupportedHostPlatformFailure failure `shouldBe` True

    it "does not match ordinary build failures" do
      let failure =
            T.unlines
              [ "nix build failed.",
                "error: builder for '/nix/store/example.drv' failed with exit code 2",
                "make: *** [Makefile:10: all] Error 2"
              ]

      Nix.isUnsupportedHostPlatformFailure failure `shouldBe` False

  describe "allowUnsupportedSystem build options" do
    it "preserves common policy while allowing unsupported systems" do
      let options = Utils.nixBuildOptionsWith Utils.nixCommonOptionsAllowUnsupported
      let config = lookupArg "config" options

      options `shouldSatisfy` containsSequence ["--option", "sandbox", "true"]
      config `shouldSatisfy` maybe False (List.isInfixOf "allowUnfree = true")
      config `shouldSatisfy` maybe False (List.isInfixOf "allowAliases = false")
      config `shouldSatisfy` maybe False (List.isInfixOf "allowUnsupportedSystem = true")

containsSequence :: (Eq a) => [a] -> [a] -> Bool
containsSequence needle haystack =
  any (needle `List.isPrefixOf`) (List.tails haystack)

lookupArg :: String -> [String] -> Maybe String
lookupArg name ("--arg" : key : value : rest)
  | key == name = Just value
  | otherwise = lookupArg name (key : value : rest)
lookupArg name (_ : rest) = lookupArg name rest
lookupArg _ [] = Nothing
