{
  appimageTools,
  fetchurl,
  writeTextDir,
  policies ? { },
}:
let
  pname = "helium";
  version = "0.23.3.1";
  src = fetchurl {
    url = "https://github.com/imputnet/helium-linux/releases/download/${version}/helium-${version}-x86_64.AppImage";
    hash = "sha256-2Xxfcx017x7F1S7w1cErx8FFkMgvWcKZdZG8EKZOt7Q=";
  };
  contents = appimageTools.extract { inherit pname version src; };
  policyDir = writeTextDir "managed/helium.json" (builtins.toJSON policies);
in
appimageTools.wrapType2 {
  inherit pname version src;
  extraBwrapArgs = [ "--ro-bind ${policyDir} /etc/chromium/policies" ];
  extraInstallCommands = ''
    install -Dm644 ${contents}/helium.desktop $out/share/applications/helium.desktop
    install -Dm644 ${contents}/helium.png $out/share/icons/hicolor/256x256/apps/helium.png
    substituteInPlace $out/share/applications/helium.desktop --replace-quiet 'Exec=AppRun' 'Exec=helium'
  '';
  meta.platforms = [ "x86_64-linux" ];
}
