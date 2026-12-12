{ inputs, pkgs }:

let
  archBySystem = {
    x86_64-linux = "x64";
    aarch64-linux = "arm64";
  };

  system = pkgs.stdenv.hostPlatform.system;
  arch = archBySystem.${system} or (throw "t3-cli: unsupported system ${system}");

  lines = pkgs.lib.splitString "\n" (builtins.readFile inputs.t3code-sums);
  parseLine =
    line:
    let
      m = builtins.match "^([0-9a-f]{64})[[:space:]]+\\*?(t3-([0-9][^[:space:]]*)-linux-${arch}\\.tar\\.gz)$" line;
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
      throw "t3-cli: no linux-${arch} entry found in t3code-sums";
in
pkgs.stdenvNoCC.mkDerivation {
  pname = "t3-cli";
  inherit (release) version;

  src = pkgs.fetchurl {
    url = "https://github.com/martintrojer/t3code/releases/download/v${release.version}/${release.filename}";
    inherit (release) sha256;
  };

  nativeBuildInputs = [ pkgs.autoPatchelfHook ];
  buildInputs = [ pkgs.stdenv.cc.cc.lib ];
  # Optional GPU/musl prebuilds shipped inside node_modules are unused on glibc/headless hosts.
  autoPatchelfIgnoreMissingDeps = [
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
    platforms = builtins.attrNames archBySystem;
    mainProgram = "t3";
  };
}
