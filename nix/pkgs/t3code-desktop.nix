# Wraps the upstream T3 Code AppImage because nixpkgs-unstable lags behind
# upstream's fast release cadence (and builds Electron + Node from source).
{ pkgs }:

let
  manifest = builtins.fromJSON (builtins.readFile ../manifests/t3code.json);
  system = pkgs.stdenv.hostPlatform.system;
  release = manifest.desktop.${system} or (throw "t3code-desktop: unsupported system ${system}");
  inherit (manifest) version;
  pname = "t3code";

  src = pkgs.fetchurl {
    url = "https://github.com/pingdotgg/t3code/releases/download/v${version}/${release.filename}";
    inherit (release) hash;
  };

  appimageContents = pkgs.appimageTools.extract {
    inherit pname version src;
  };
in
pkgs.appimageTools.wrapType2 {
  inherit pname version src;

  extraInstallCommands = ''
    desktop=$(find "${appimageContents}" -maxdepth 1 -name '*.desktop' | head -n 1)
    if [[ -n "$desktop" ]]; then
      install -Dm444 "$desktop" "$out/share/applications/${pname}.desktop"
      substituteInPlace "$out/share/applications/${pname}.desktop" \
        --replace-warn 'Exec=AppRun' "Exec=${pname}"
    fi
    if [[ -d "${appimageContents}/usr/share/icons" ]]; then
      cp -r "${appimageContents}/usr/share/icons" "$out/share/"
    fi
  '';

  meta = {
    description = "T3 Code desktop app (upstream AppImage)";
    homepage = "https://t3.codes";
    platforms = builtins.attrNames manifest.desktop;
    mainProgram = pname;
  };
}
