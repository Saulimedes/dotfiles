{ lib, stdenvNoCC, curl, jq, cacert }:
let
  # pling.com download links expire, so look them up through the API
  pling = id: file: hash:
    stdenvNoCC.mkDerivation {
      name = file;
      nativeBuildInputs = [ curl jq cacert ];
      outputHash = hash;
      outputHashMode = "flat";
      buildCommand = ''
        url=$(curl -fsSL "https://api.kde-look.org/ocs/v1/content/data/${id}?format=json" |
          jq -er --arg f "${file}" '.data[0] as $d | $d | to_entries[]
            | select((.key | test("^downloadname")) and .value == $f)
            | $d["downloadlink" + (.key | ltrimstr("downloadname"))]')
        curl -fsSL -o $out "$url"
      '';
    };
  sources = [
    (pling "1244392" "TheDot-Dark-1.0.tar.gz" "sha256-qJOIy66WmVv/oDtFbyCRWBs3G8i338VvSC/lIa3zQho=")
    (pling "1244392" "TheDot-Transparent-1.0.tar.gz" "sha256-pATxX0rseAK/xOJst/I2nql3kO9Sw5ALRN2eInXUHgE=")
    (pling "1457884" "Future-dark-cursors.tar.gz" "sha256-sbQ/Ho3im7vrUpWAP5lO/dOpEhz74hTV8Sggb6KcOF0=")
    (pling "1457141" "Future-cursors.tar.gz" "sha256-2N4/ybTVg2FWfZZhxuCe7wAXV2DlhX/yR6OQ9fWze4Y=")
  ];
in
stdenvNoCC.mkDerivation {
  name = "extra-cursors";
  buildCommand = ''
    mkdir -p $out/share/icons
    for src in ${lib.escapeShellArgs sources}; do
      tar xzf "$src" -C $out/share/icons
    done
  '';
}
