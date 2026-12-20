# Orca, an agentic development environment for running coding agents in
# parallel (https://github.com/stablyai/orca).  Not in nixpkgs; upstream ships
# only an AppImage for Linux, so wrap that.
{ appimageTools, fetchurl }:

let
  pname = "orca";
  version = "1.4.316";

  src = fetchurl {
    url = "https://github.com/stablyai/orca/releases/download/v${version}/orca-linux.AppImage";
    hash = "sha256-5yY+cpDViH/u77obEYEMad7b74pNgxIN66x/CzBc2RE=";
  };

  contents = appimageTools.extractType2 { inherit pname version src; };
in
appimageTools.wrapType2 {
  inherit pname version src;

  extraInstallCommands = ''
    install -Dm444 ${contents}/orca-ide.desktop -t $out/share/applications
    substituteInPlace $out/share/applications/orca-ide.desktop \
      --replace-fail 'Exec=AppRun' 'Exec=${pname}'
    cp -r ${contents}/usr/share/icons $out/share/icons
  '';
}
