{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Skiplist
  ( packageName,
    content,
    attrPath,
    checkResult,
    python,
    skipOutpathCalc,
  )
where

import Data.Foldable (find)
import qualified Data.Text as T
import OurPrelude

type Skiplist = [(Text -> Bool, Text)]

type TextSkiplister m =
  (MonadError Text m) =>
  Text ->
  m ()

attrPath :: TextSkiplister m
attrPath = skiplister attrPathList

packageName :: TextSkiplister m
packageName name =
  if name == "elementary-xfce-icon-theme" -- https://github.com/NixOS/nixpkgs-update/issues/63
    then return ()
    else skiplister nameList name

content :: TextSkiplister m
content = skiplister contentList

checkResult :: TextSkiplister m
checkResult = skiplister checkResultList

skipOutpathCalc :: TextSkiplister m
skipOutpathCalc = skiplister skipOutpathCalcList

attrPathList :: Skiplist
attrPathList =
  [ prefix "lxqt" "Packages for lxqt are currently skipped.",
    prefix
      "altcoins.bitcoin"
      "@roconnor asked for a skip on this until something can be done with GPG signatures https://github.com/NixOS/nixpkgs/commit/77f3ac7b7638b33ab198330eaabbd6e0a2e751a9",
    eq "sqlite-interactive" "it is an override",
    eq "harfbuzzFull" "it is an override",
    prefix
      "luanti-"
      "luanti-server and luanti-client are different outputs for the luanti package",
    prefix
      "mate."
      "mate packages are upgraded in lockstep https://github.com/NixOS/nixpkgs/pull/50695#issuecomment-441338593",
    prefix
      "deepin"
      "deepin packages are upgraded in lockstep https://github.com/NixOS/nixpkgs/pull/52327#issuecomment-447684194",
    prefix
      "rocmPackages"
      "rocm packages are upgraded in lockstep https://github.com/NixOS/nixpkgs/issues/385294",
    prefix
      "monero-"
      "monero-cli and monero-gui packages are upgraded in lockstep",
    prefix
      "element-desktop"
      "@Ma27 asked to skip",
    prefix
      "element-web"
      "has to be updated along with element-desktop",
    prefix
      "keybinder"
      "it has weird tags. see nixpkgs-update#232",
    infixOf
      "pysc2"
      "crashes nixpkgs-update",
    infixOf
      "tornado"
      "python updatescript updates pinned versions",
    eq "spire-agent" "spire-server and spire-agent are different outputs for spire package",
    eq "spire-server" "spire-server and spire-agent are different outputs for spire package",
    eq "imagemagick_light" "same file and version as imagemagick",
    eq "imagemagickBig" "same file and version as imagemagick",
    eq "libheimdal" "alias of heimdal",
    eq "minio_legacy_fs" "@bachp asked to skip",
    eq "flint" "update repeatedly exceeded the 6h timeout",
    eq "keepmenu" "update repeatedly exceeded the 6h timeout",
    eq "klee" "update repeatedly exceeded the 6h timeout",
    eq "dumbpipe" "update repeatedly exceeded the 6h timeout",
    eq "python3Packages.aiosonic" "update repeatedly exceeded the 6h timeout",
    eq "python3Packages.guidata" "update repeatedly exceeded the 6h timeout",
    eq "router" "update repeatedly exceeded the 6h timeout",
    eq "wifite2" "update repeatedly exceeded the 6h timeout",
    eq "granian" "update repeatedly exceeded the 6h timeout",
    eq "python3Packages.granian" "update repeatedly exceeded the 6h timeout",
    eq "vlagent" "updates via victorialogs package",
    eq "vmagent" "updates via victoriametrics package",
    eq "qemu_full" "updates via qemu package",
    eq "qemu_kvm" "updates via qemu package",
    eq "qemu_test" "updates via qemu package",
    eq "qemu-user" "updates via qemu package",
    eq "qemu-utils" "updates via qemu package",
    eq "ollama-rocm" "only `ollama` is explicitly updated (defined in the same file)",
    eq "ollama-cuda" "only `ollama` is explicitly updated (defined in the same file)",
    eq "python3Packages.mmengine" "takes way too long to build",
    eq "bitwarden-directory-connector-cli" "src is aliased to bitwarden-directory-connector",
    eq "vaultwarden-mysql" "src is aliased to vaultwarden",
    eq "vaultwarden-postgresql" "src is aliased to vaultwarden",
    eq "dune" "same as dune_3",
    eq "kanata-with-cmd" "same src as kanata",
    eq "curlFull" "same as curl",
    eq "curlMinimal" "same as curl",
    eq
      "azure-sdk-for-cpp.curl"
      "same as curl",
    eq
      "yt-dlp-light"
      "updates via yt-dlp",
    eq "libkrun-sev" "same as libkrun",
    eq "libkrun-tdx" "same as libkrun",
    eq "netbird-management" "same as netbird",
    eq "netbird-proxy" "same as netbird",
    eq "netbird-relay" "same as netbird",
    eq "netbird-signal" "same as netbird",
    eq "netbird-ui" "same as netbird",
    eq "netbird-upload" "same as netbird",
    eq "syncstorage-rs-mysql" "same as syncstorage-rs",
    eq "syncstorage-rs-pgsql" "same as syncstorage-rs",
    eq "systemdLibs" "same as systemd",
    eq "systemdMinimal" "same as systemd",
    eq "systemdUkify" "same as systemd",
    eq "unbound-full" "same as unbound",
    eq "unbound-with-systemd" "same as unbound",
    eq "helmfile-wrapped" "same as helmfile"

    eq "calico-apiserver" "same as calicoctl",
    eq "calico-app-policy" "same as calicoctl",
    eq "calico-cni-plugin" "same as calicoctl",
    eq "calico-kube-controllers" "same as calicoctl",
    eq "calico-pod2daemon" "same as calicoctl",
    eq "calico-typha" "same as calicoctl",
    eq "confd-calico" "same as calicoctl"
  ]

nameList :: Skiplist
nameList =
  [ prefix "r-" "we don't know how to find the attrpath for these",
    infixOf "jquery" "this isn't a real package",
    infixOf "google-cloud-sdk" "complicated package",
    infixOf "github-release" "complicated package",
    infixOf "perl" "currently don't know how to update perl",
    infixOf "cdrtools" "We keep downgrading this by accident.",
    infixOf "gst" "gstreamer plugins are kept in lockstep.",
    infixOf "electron" "multi-platform srcs in file.",
    infixOf "xfce" "@volth asked to not update xfce",
    infixOf "cmake-cursesUI-qt4UI" "Derivation file is complicated",
    infixOf "iana-etc" "@mic92 takes care of this package",
    eq "isl" "multi-version long building package",
    infixOf "qscintilla" "https://github.com/NixOS/nixpkgs-update/issues/51",
    eq "itstool" "https://github.com/NixOS/nixpkgs/pull/41339",
    infixOf
      "virtualbox"
      "nixpkgs-update cannot handle updating the guest additions https://github.com/NixOS/nixpkgs/pull/42934",
    eq
      "avr-binutils"
      "https://github.com/NixOS/nixpkgs/pull/43787#issuecomment-408649537",
    eq
      "iasl"
      "two updates had to be reverted, https://github.com/NixOS/nixpkgs/pull/46272",
    eq
      "meson"
      "https://github.com/NixOS/nixpkgs/pull/47024#issuecomment-423300633",
    eq
      "burp"
      "skipped until better versioning schema https://github.com/NixOS/nixpkgs/pull/46298#issuecomment-419536301",
    eq "chromedriver" "complicated package",
    eq
      "gitlab-shell"
      "@globin asked to skip in https://github.com/NixOS/nixpkgs/pull/52294#issuecomment-447653417",
    eq
      "gitlab-workhorse"
      "@globin asked to skip in https://github.com/NixOS/nixpkgs/pull/52286#issuecomment-447653409",
    eq
      "gitlab-elasticsearch-indexer"
      "@yayayayaka asked to skip in https://github.com/NixOS/nixpkgs/pull/244074#issuecomment-1641657015",
    eq "reposurgeon" "takes way too long to build",
    eq "kodelife" "multiple system hashes need to be updated at once",
    eq "openbazaar" "multiple system hashes need to be updated at once",
    eq "stalwart-mail-enterprise" "stalwart-mail-enterprise follows stalwart-mail, that should be updated instead",
    eq "eaglemode" "build hangs or takes way too long",
    eq "autoconf" "@prusnak asked to skip",
    eq "abseil-cpp" "@andersk asked to skip",
    eq "_7zz-rar" "will be updated by _7zz proper",
    eq "ncbi-vdb" "updating this alone breaks sratoolkit",
    eq "sratoolkit" "tied to version of ncbi-vdb",
    eq "libsignal-ffi" "must match the version required by mautrix-signal",
    eq
      "floorp"
      "big package, does not update hashes correctly (https://github.com/NixOS/nixpkgs/pull/424715#issuecomment-3163626684)",
    eq
      "discord-ptb"
      "updates through discord only https://github.com/NixOS/nixpkgs/issues/468956",
    eq
      "discord-canary"
      "updates through discord only https://github.com/NixOS/nixpkgs/issues/468956",
    eq
      "discord-development"
      "updates through discord only https://github.com/NixOS/nixpkgs/issues/468956"
  ]

contentList :: Skiplist
contentList =
  [ infixOf "nixpkgs-update: no auto update" "Derivation file opts-out of auto-updates",
    infixOf "DO NOT EDIT" "Derivation file says not to edit it",
    infixOf "Do not edit!" "Derivation file says not to edit it",
    -- Skip packages that have special builders
    infixOf "buildRustCrate" "Derivation contains buildRustCrate",
    infixOf "buildRubyGem" "Derivation contains buildRubyGem",
    infixOf "bundlerEnv" "Derivation contains bundlerEnv",
    infixOf "buildPerlPackage" "Derivation contains buildPerlPackage",
    -- Specific skips for classes of packages
    ((\input -> T.isInfixOf "teams.gnome" input && not (T.isInfixOf "teams.gnome-" input)), "Do not update GNOME during a release cycle"),
    infixOf "https://downloads.haskell.org/ghc/" "GHC packages are versioned per file"
  ]

checkResultList :: Skiplist
checkResultList =
  [ infixOf
      "busybox"
      "- busybox result is not automatically checked, because some binaries kill the shell",
    infixOf
      "gjs"
      "- gjs result is not automatically checked, because some tests take a long time to run",
    infixOf
      "casperjs"
      "- casperjs result is not automatically checked, because some tests take a long time to run",
    binariesStickAround "kicad",
    binariesStickAround "fcitx",
    binariesStickAround "x2goclient",
    binariesStickAround "gpg-agent",
    binariesStickAround "dirmngr",
    binariesStickAround "barrier",
    binariesStickAround "fail2ban",
    binariesStickAround "zed",
    binariesStickAround "haveged"
  ]

skipOutpathCalcList :: Skiplist
skipOutpathCalcList =
  [ eq "firefox-beta-bin-unwrapped" "master",
    eq "firefox-devedition-bin-unwrapped" "master",
    -- "firefox-release-bin-unwrapped" is unneeded here because firefox-bin is a dependency of other packages that Hydra doesn't ignore.
    prefix "linuxKernel.kernels" "master",
    eq "bmake" "staging" -- mass rebuild only on darwin
  ]

binariesStickAround :: Text -> (Text -> Bool, Text)
binariesStickAround name =
  infixOf name ("- " <> name <> " result is not automatically checked because some binaries stick around")

skiplister :: Skiplist -> TextSkiplister m
skiplister skiplist input = forM_ result throwError
  where
    result = snd <$> find (\(isSkiplisted, _) -> isSkiplisted input) skiplist

prefix :: Text -> Text -> (Text -> Bool, Text)
prefix part reason = ((part `T.isPrefixOf`), reason)

infixOf :: Text -> Text -> (Text -> Bool, Text)
infixOf part reason = ((part `T.isInfixOf`), reason)

eq :: Text -> Text -> (Text -> Bool, Text)
eq part reason = ((part ==), reason)

python :: (Monad m) => Int -> Text -> ExceptT Text m ()
python numPackageRebuilds derivationContents =
  tryAssert
    ( "Python package with too many package rebuilds "
        <> (T.pack . show) numPackageRebuilds
        <> "  > "
        <> tshow maxPackageRebuild
    )
    (not isPython || numPackageRebuilds <= maxPackageRebuild)
  where
    isPython = "buildPythonPackage" `T.isInfixOf` derivationContents
    maxPackageRebuild = 100
