{ pkgs }:

let
  manifest = builtins.fromJSON (builtins.readFile ../manifests/rex-release.json);

  archBySystem = {
    x86_64-linux = "amd64";
    aarch64-linux = "arm64";
  };

  system = pkgs.stdenv.hostPlatform.system;
  arch = archBySystem.${system} or (throw "rex-server: unsupported system ${system}");
  filename = "rex-linux-${arch}.tar.gz";

  matching = builtins.filter (
    a: a.os == "linux" && a.arch == arch && a.filename == filename
  ) manifest.artifacts;

  artifact =
    if matching != [ ] then
      builtins.head matching
    else
      throw "rex-server: ${filename} not found in rex-release manifest (${manifest.version})";
in
pkgs.stdenvNoCC.mkDerivation {
  pname = "rex-server";
  inherit (manifest) version;

  src = pkgs.fetchurl {
    url = artifact.downloadUrl;
    inherit (artifact) sha256;
  };

  sourceRoot = ".";
  nativeBuildInputs = [ pkgs.autoPatchelfHook ];

  dontConfigure = true;
  dontBuild = true;

  installPhase = ''
    runHook preInstall
    install -Dm755 rex "$out/bin/rex"
    ln -s rex "$out/bin/rex-open"
    runHook postInstall
  '';

  meta = {
    description = "Rex personal terminal server (Linux)";
    homepage = "https://superlogical.com";
    platforms = builtins.attrNames archBySystem;
    mainProgram = "rex";
  };
}
