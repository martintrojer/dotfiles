{ pkgs }:

let
  manifest = builtins.fromJSON (builtins.readFile ../manifests/rex.json);
  system = pkgs.stdenv.hostPlatform.system;
  artifact = manifest.artifacts.${system} or (throw "rex-server: unsupported system ${system}");
in
pkgs.stdenvNoCC.mkDerivation {
  pname = "rex-server";
  inherit (manifest) version;

  src = pkgs.fetchurl {
    inherit (artifact) url sha256;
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
    platforms = builtins.attrNames manifest.artifacts;
    mainProgram = "rex";
  };
}
