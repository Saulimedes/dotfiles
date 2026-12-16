{ lib, ... }:
{
  xdg.configFile = {
    "labwc/rc.xml".source = ./config/labwc/rc.xml;
    "labwc/environment".source = ./config/labwc/environment;
    "labwc/autostart".source = ./config/labwc/autostart;
  };

  home.activation.lxqtSession = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    if [ ! -e "$HOME/.config/lxqt/session.conf" ]; then
      run mkdir -p "$HOME/.config/lxqt"
      printf '[General]\ncompositor=labwc\nlock_command_wayland=swaylock -f -c 000000\n' > "$HOME/.config/lxqt/session.conf"
    fi
  '';

  programs.brave = {
    enable = true;
    package = null; # brave-origin is installed system-wide; this only writes the extension policy
    extensions = [
      { id = "nngceckbapebfimnlniiiahkandclblb"; } # Bitwarden Password Manager
      { id = "ponfpcnoihfmfllpaingbgckeeldkhle"; } # Enhancer for YouTube
      { id = "cclelndahbckbenkjhflpdbgdldlbecc"; } # Get cookies.txt LOCALLY
      { id = "gebbhagfogifgggkldgodflihgfeippi"; } # Return YouTube Dislike
      { id = "mnjggcdmjocbbbhaepdhchncahnbgone"; } # SponsorBlock for YouTube
      { id = "dhdgffkkebhmkfjojejmpbldmpobfkfo"; } # Tampermonkey
      { id = "gbmgphmejlcoihgedabhgjdkcahacjlj"; } # Wallabagger
    ];
  };
}
