# Wraps the upstream T3 Code AppImage because nixpkgs-unstable lags behind
# upstream's fast release cadence (and builds Electron + Node from source).
{ inputs, pkgs }:

let
  raw = builtins.readFile inputs.t3code-release-linux;
  lines = pkgs.lib.splitString "\n" raw;
  versionMatches = builtins.filter (x: x != null) (
    map (
      line:
      let
        m = builtins.match "^version:[[:space:]]*'?([0-9][^[:space:]'\"]+)'?[[:space:]]*$" line;
      in
      if m == null then null else builtins.head m
    ) lines
  );
  # Match inside `files:` so artifact ordering (AppImage vs .deb) cannot break it.
  sha512Match = builtins.match ".*-[[:space:]]+url:[[:space:]]*T3-Code-x86_64\\.AppImage[[:space:]]*\n[[:space:]]+sha512:[[:space:]]*([A-Za-z0-9+/=]+).*" raw;

  version =
    if versionMatches != [ ] then
      builtins.head versionMatches
    else
      throw "t3code-desktop: version not found in t3code-release-linux";

  sha512 =
    if sha512Match != null then
      builtins.head sha512Match
    else
      throw "t3code-desktop: sha512 not found in t3code-release-linux";

  pname = "t3code";

  src = pkgs.fetchurl {
    url = "https://github.com/martintrojer/t3code/releases/download/v${version}/T3-Code-x86_64.AppImage";
    hash = "sha512-${sha512}";
  };

  appimageContents = pkgs.appimageTools.extractType2 {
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
    platforms = [ "x86_64-linux" ];
    mainProgram = pname;
  };
}
