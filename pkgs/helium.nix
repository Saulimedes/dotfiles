{ appimageTools, fetchurl }:
let
  pname = "helium";
  version = "0.23.3.1";
  src = fetchurl {
    url = "https://github.com/imputnet/helium-linux/releases/download/${version}/helium-${version}-x86_64.AppImage";
    hash = "sha256-2Xxfcx017x7F1S7w1cErx8FFkMgvWcKZdZG8EKZOt7Q=";
  };
  contents = appimageTools.extract { inherit pname version src; };
in
appimageTools.wrapType2 {
  inherit pname version src;
  extraInstallCommands = ''
    install -Dm644 ${contents}/helium.desktop $out/share/applications/helium.desktop
    install -Dm644 ${contents}/helium.png $out/share/icons/hicolor/256x256/apps/helium.png
    substituteInPlace $out/share/applications/helium.desktop --replace-quiet 'Exec=AppRun' 'Exec=helium'
  '';
  meta.platforms = [ "x86_64-linux" ];
}
