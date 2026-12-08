{ config, lib, pkgs, dotfilesDir, pkgs-unstable, ... }:
let
  rec' = source: {
    inherit source;
    recursive = true;
  };
  path = "/run/current-system/sw/bin:/etc/profiles/per-user/${config.home.username}/bin:%h/.local/bin";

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

  noctalia = pkgs.writeShellScript "noctalia-session" ''
    case ''${XDG_CURRENT_DESKTOP:-} in
      labwc*|[Ww]ayfire*) export NOCTALIA_CONFIG_HOME="$HOME/.config/noctalia-labwc" ;;
      [Uu]mbriel*) export NOCTALIA_CONFIG_HOME="$HOME/.config/noctalia-umbriel" ;;
      ewm*) export NOCTALIA_CONFIG_HOME="$HOME/.config/noctalia-ewm" ;;
    esac
    exec ${pkgs-unstable.noctalia}/bin/noctalia
  '';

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
    "niri/config.kdl".source = ./config/niri/config.kdl;
    "labwc/rc.xml".source = ./config/labwc/rc.xml;
    "labwc/menu.xml".source = ./config/labwc/menu.xml;
    "labwc/environment".source = ./config/labwc/environment;
    "labwc/autostart".source = ./config/labwc/autostart;
    "labwc/shutdown".source = ./config/labwc/shutdown;
    "umbriel/config.toml".source = ./config/umbriel/config.toml;
    "hypr" = rec' ./config/hypr;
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

  systemd.user.targets.labwc-session.Unit = {
    Description = "labwc session";
    BindsTo = [ "graphical-session.target" ];
    Wants = [ "graphical-session-pre.target" ];
    After = [ "graphical-session-pre.target" ];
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
      Service.ExecCondition = "/bin/sh -c '[ \"$XDG_CURRENT_DESKTOP\" != COSMIC ]'";
      Service.Environment = [ "PATH=${pkgs.python3.withPackages (p: [ p.pillow ])}/bin:${path}" ];
      Service.Restart = "always";
    };
    hyprpolkitagent = graphicalUnit "Polkit authentication agent" "${pkgs.hyprpolkitagent}/libexec/hyprpolkitagent" { };
  };

  home.packages = [ pkgs-unstable.nirius pkgs.ycwd ];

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
