{-# LANGUAGE OverloadedStrings #-}

module OutpathsSpec where

import qualified Control.Exception as E
import qualified Data.ByteString as BS
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Vector as V
import GHC.IO.Encoding (getLocaleEncoding, setLocaleEncoding)
import qualified Outpaths
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.IO (TextEncoding, latin1, mkTextEncoding, utf8)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import qualified Utils

rebuilds :: T.Text -> T.Text -> (Int, [T.Text])
rebuilds baseline edited =
  let diff = S.difference (Outpaths.parseResults baseline) (Outpaths.parseResults edited)
   in (S.size diff, V.toList (Outpaths.packageRebuilds diff))

withEnvVar :: String -> String -> IO a -> IO a
withEnvVar key val action =
  E.bracket
    (lookupEnv key <* setEnv key val)
    (\old -> maybe (unsetEnv key) (setEnv key) old)
    (const action)

withCachedBytes :: TextEncoding -> BS.ByteString -> IO a -> IO a
withCachedBytes encoding bytes action =
  withSystemTempDirectory "outpaths-cache-test" \dir ->
    withEnvVar "CACHE_DIRECTORY" dir do
      cacheDir <- Utils.outpathCacheDir
      BS.writeFile (cacheDir <> "/deadbeef") bytes
      E.bracket getLocaleEncoding setLocaleEncoding \_ -> do
        setLocaleEncoding encoding
        action

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "parseResults" do
    let row = "foo.x86_64-linux  /nix/store/aaa"
        line = row <> "\n"

    it "ignores changes in column padding" do
      rebuilds line "foo.x86_64-linux     /nix/store/aaa\n" `shouldBe` (0, [])

    it "keeps output names, order and every path" do
      let outputs = "foo.x86_64-linux  doc=/a;/b\n"
      rebuilds outputs "foo.x86_64-linux  dev=/a;/b\n" `shouldBe` (1, ["foo"])
      rebuilds outputs "foo.x86_64-linux  /b;doc=/a\n" `shouldBe` (1, ["foo"])
      rebuilds outputs "foo.x86_64-linux  doc=/a;/c\n" `shouldBe` (1, ["foo"])

    it "counts changed architectures separately and the package once" do
      let table path = T.unlines ["a.b.x86_64-linux  " <> path, "a.b.aarch64-linux  " <> path]
      rebuilds (table "/a") (table "/b") `shouldBe` (2, ["a.b"])

    it "preserves the empty record at the end of the input" do
      rebuilds line row `shouldBe` (1, [""])
      rebuilds "" line `shouldBe` (0, [])
      rebuilds line "" `shouldBe` (1, ["foo"])

    it "keeps the package name empty for dotless attributes" do
      rebuilds "tested /a" "tested /b" `shouldBe` (1, [""])

    it "strips all dots before the architecture" do
      rebuilds "foo..x86_64-linux  /nix/store/aaa\n" line `shouldBe` (0, [])

    it "requires a literal space to end the attribute" do
      rebuilds "foo.x86_64-linux\t/nix/store/aaa\n" line `shouldBe` (1, ["foo"])
      rebuilds (line <> "\n") line `shouldBe` (1, [""])
      rebuilds "bad\n\0=;\n" line `shouldBe` (1, [""])

  describe "lookupOutPathByRev" do
    let lookupCache = Outpaths.lookupOutPathByRev "deadbeef"
        row = "préfix.x86_64-linux  /nix/store/aaa\n"
        encoded = T.encodeUtf8 row

    it "rejects invalid bytes in a UTF-8 locale" do
      withCachedBytes utf8 (encoded <> BS.singleton 0xff) $
        lookupCache `shouldThrow` anyIOException

    it "rejects UTF-8 outside the ASCII range in the C locale" do
      ascii <- mkTextEncoding "ASCII"
      withCachedBytes ascii encoded $
        lookupCache `shouldThrow` anyIOException

    it "decodes non-ASCII cache entries using the locale encoding" do
      withCachedBytes utf8 encoded $
        lookupCache `shouldReturn` Just row
      withCachedBytes latin1 "pr\233fix.x86_64-linux  /nix/store/aaa\n" $
        lookupCache `shouldReturn` Just row
