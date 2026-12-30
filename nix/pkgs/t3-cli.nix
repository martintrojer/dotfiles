{ pkgs }:

let
  manifest = builtins.fromJSON (builtins.readFile ../manifests/t3code.json);
  system = pkgs.stdenv.hostPlatform.system;
  release = manifest.cli.${system} or (throw "t3-cli: unsupported system ${system}");
in
pkgs.stdenvNoCC.mkDerivation {
  pname = "t3-cli";
  inherit (manifest) version;

  src = pkgs.fetchurl {
    url = "https://github.com/pingdotgg/t3code/releases/download/v${manifest.version}/${release.filename}";
    inherit (release) sha256;
  };

  nativeBuildInputs = pkgs.lib.optionals pkgs.stdenv.hostPlatform.isLinux [
    pkgs.autoPatchelfHook
  ];
  buildInputs = pkgs.lib.optionals pkgs.stdenv.hostPlatform.isLinux [
    pkgs.stdenv.cc.cc.lib
  ];
  # Optional GPU/musl prebuilds shipped inside node_modules are unused on glibc/headless hosts.
  autoPatchelfIgnoreMissingDeps = pkgs.lib.optionals pkgs.stdenv.hostPlatform.isLinux [
    "libc.musl-x86_64.so.1"
    "libc.musl-aarch64.so.1"
    "libvulkan.so.1"
  ];

  dontConfigure = true;
  dontBuild = true;
  # `t3` is a single-executable binary with an appended JS/runtime payload; stripping corrupts it.
  dontStrip = true;

  installPhase = ''
    runHook preInstall
    mkdir -p "$out/lib/t3" "$out/bin"
    cp -a . "$out/lib/t3/"
    ln -s ../lib/t3/t3 "$out/bin/t3"
    runHook postInstall
  '';

  meta = {
    description = "T3 Code headless server and CLI";
    homepage = "https://t3.codes";
    platforms = builtins.attrNames manifest.cli;
    mainProgram = "t3";
  };
}
