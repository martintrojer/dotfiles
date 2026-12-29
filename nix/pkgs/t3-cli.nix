{ pkgs }:

let
  targetBySystem = {
    x86_64-linux = "linux-x64";
    aarch64-linux = "linux-arm64";
    aarch64-darwin = "darwin-arm64";
  };

  system = pkgs.stdenv.hostPlatform.system;
  target = targetBySystem.${system} or (throw "t3-cli: unsupported system ${system}");

  lines = pkgs.lib.splitString "\n" (builtins.readFile ../manifests/t3code-SHA256SUMS);
  parseLine =
    line:
    let
      m = builtins.match "^([0-9a-f]{64})[[:space:]]+\\*?(t3-([0-9][^[:space:]]*)-${target}\\.tar\\.gz)$" line;
    in
    if m == null then
      null
    else
      {
        sha256 = builtins.elemAt m 0;
        filename = builtins.elemAt m 1;
        version = builtins.elemAt m 2;
      };

  matches = builtins.filter (x: x != null) (map parseLine lines);
  release =
    if matches != [ ] then
      builtins.head matches
    else
      throw "t3-cli: no ${target} entry found in t3code-sums";
in
pkgs.stdenvNoCC.mkDerivation {
  pname = "t3-cli";
  inherit (release) version;

  src = pkgs.fetchurl {
    url = "https://github.com/pingdotgg/t3code/releases/download/v${release.version}/${release.filename}";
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
    platforms = builtins.attrNames targetBySystem;
    mainProgram = "t3";
  };
}
