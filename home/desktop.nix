{ config, lib, pkgs, dotfilesDir, pkgs-unstable, ... }:
let
  rec' = source: {
    inherit source;
    recursive = true;
  };
  path = "/run/current-system/sw/bin:/etc/profiles/per-user/${config.home.username}/bin:%h/.local/bin";

  waitalt = pkgs.writeCBin "waitalt" ''
    #include <fcntl.h>
    #include <glob.h>
    #include <linux/input.h>
    #include <string.h>
    #include <sys/ioctl.h>
    #include <unistd.h>

    static int down(int fd, int code) {
      unsigned char k[KEY_MAX / 8 + 1];
      memset(k, 0, sizeof k);
      if (ioctl(fd, EVIOCGKEY(sizeof k), k) < 0) return 0;
      return (k[code / 8] >> (code % 8)) & 1;
    }

    int main(void) {
      int fds[64], n = 0;
      glob_t g;
      if (glob("/dev/input/event*", 0, 0, &g)) return 2;
      for (size_t i = 0; i < g.gl_pathc && n < 64; i++) {
        int fd = open(g.gl_pathv[i], O_RDONLY | O_NONBLOCK);
        if (fd >= 0) fds[n++] = fd;
      }
      if (!n) return 2;
      for (;;) {
        int held = 0;
        for (int i = 0; i < n; i++)
          held |= down(fds[i], KEY_LEFTALT) | down(fds[i], KEY_RIGHTALT);
        if (!held) return 0;
        usleep(15000);
      }
    }
  '';

  autofloat = pkgs.writeShellApplication {
    name = "niri-autofloat";
    runtimeInputs = [ pkgs.niri pkgs.jq ];
    text = ''
      declare -A seen
      state="''${XDG_RUNTIME_DIR:-/tmp}/layout-mode"
      niri msg --json event-stream \
        | jq --unbuffered -r '
            (.WindowsChanged.windows[]? | "seen\t\(.id)\t\t"),
            (.WindowOpenedOrChanged.window // empty | select(.app_id != "mpv") | "win\t\(.id)\t\(.is_floating)\t\(.title // "")")' \
        | while IFS=$'\t' read -r kind id floating title; do
            [[ -v "seen[$id]" ]] && continue
            seen[$id]=1
            [ "$kind" = win ] || continue
            if [[ "$title" =~ ^emacs-(launcher|windows|power|displays|capture)$ ]]; then
              continue
            fi
            mode=$(cat "$state" 2>/dev/null || echo tiling)
            if [ "$mode" = tiling ]; then
              [ "$floating" = true ] && niri msg action move-window-to-tiling --id "$id"
            else
              [ "$floating" = false ] && niri msg action move-window-to-floating --id "$id"
              ( sleep 0.5; niri msg action center-window --id "$id" ) &
            fi
          done
    '';
  };

  niriOnly = [ "WAYLAND_DISPLAY" "NIRI_SOCKET" ];

  noctalia = "${pkgs-unstable.noctalia}/bin/noctalia";

  graphicalUnit =
    description: exec: extra:
    lib.recursiveUpdate {
      Unit = {
        Description = description;
        PartOf = [ "graphical-session.target" ];
        After = [ "graphical-session.target" ];
        ConditionEnvironment = "WAYLAND_DISPLAY";
      };
      Service = {
        ExecStart = exec;
        Restart = "on-failure";
        RestartSec = 2;
        Environment = [ "PATH=${path}" ];
      };
      Install.WantedBy = [ "graphical-session.target" ];
    } extra;
in
{
  xdg.configFile = {
    "mango/config.conf".source = ./config/mango/config.conf;
    "quickshell/winlist/shell.qml".source = ./config/quickshell/winlist/shell.qml;
    "niri/config.kdl".source = ./config/niri/config.kdl;
    "mako/config".text = ''
      font=JetBrainsMono Nerd Font 10
      border-size=2
      border-radius=0
      padding=10
      margin=8
      default-timeout=6000
      max-visible=4
      anchor=top-right
      include=${config.xdg.configHome}/theme/current/mako.conf
    '';
  };

  systemd.user.services = {
    mako = graphicalUnit "Mako notification daemon" "${pkgs.mako}/bin/mako" {
      Service.Restart = "always";
    };
    niriusd = graphicalUnit "nirius daemon" "${pkgs-unstable.nirius}/bin/niriusd" {
      Unit.ConditionEnvironment = niriOnly;
      Service.Restart = "always";
    };
    space-history = graphicalUnit "niri focus history" "%h/.local/bin/space watch" {
      Unit.ConditionEnvironment = niriOnly;
      Service.Restart = "always";
    };
    autofloat = graphicalUnit "Float new niri windows" "${autofloat}/bin/niri-autofloat" {
      Unit.ConditionEnvironment = niriOnly;
      Service.Restart = "always";
    };
    noctalia = graphicalUnit "Noctalia shell" "${noctalia}" {
      Unit.X-SwitchMethod = "keep-old";
      Service.Environment = [ "PATH=${pkgs.python3.withPackages (p: [ p.pillow ])}/bin:${path}" ];
      Service.Restart = "always";
    };
    hyprpolkitagent = graphicalUnit "Polkit authentication agent" "${pkgs.hyprpolkitagent}/libexec/hyprpolkitagent" { };
  };

  home.packages = [ pkgs-unstable.nirius pkgs.ycwd pkgs.quickshell pkgs.wlrctl waitalt ];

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
