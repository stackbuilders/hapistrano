# The precompiled aihc executable of a GitHub release.
#
# aihc (https://aihc.app/) is the Haskell compiler that builds this project.
# Releases ship executables for aarch64-darwin and x86_64-linux only.
#
# To upgrade, change `version` and each `hash`. The hashes come from the
# SHA256SUMS file of the release; convert each one with
# `nix hash convert --hash-algo sha256 --to sri HASH`.
pkgs:
let
  version = "1.0.1";
  assets = {
    aarch64-darwin = {
      target = "apple-arm64";
      hash = "sha256-InLHR05U8e7YqwqxsFl1XBIK71zhlVOQc2HRJZo5Ac8=";
    };
    x86_64-linux = {
      target = "linux-amd64";
      hash = "sha256-xP7JEDDSZoetIEczORC3qt2AKrQz4/h38Y2vlwvHek0=";
    };
  };
  system = pkgs.stdenv.hostPlatform.system;
  asset =
    assets.${system} or (throw "aihc ${version} has no release executable for ${system}");
in
pkgs.stdenvNoCC.mkDerivation {
  pname = "aihc";
  inherit version;
  src = pkgs.fetchurl {
    url = "https://github.com/ai-haskell-compiler/aihc/releases/download/v${version}/aihc-${version}-${asset.target}.gz";
    inherit (asset) hash;
  };
  # The Linux executable is static and the macOS one links only system
  # libraries, so it needs no patching.
  dontUnpack = true;
  dontConfigure = true;
  dontBuild = true;
  dontFixup = true;
  installPhase = ''
    runHook preInstall
    mkdir -p "$out/bin"
    gzip -dc "$src" > "$out/bin/aihc"
    chmod 755 "$out/bin/aihc"
    runHook postInstall
  '';
  meta = {
    description = "Precompiled aihc ${version} from the GitHub release";
    homepage = "https://github.com/ai-haskell-compiler/aihc";
    license = pkgs.lib.licenses.unlicense;
    platforms = builtins.attrNames assets;
    mainProgram = "aihc";
  };
}
