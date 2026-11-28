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
            (.WindowOpenedOrChanged.window // empty | "win\t\(.id)\t\(.is_floating)\t\(.title // "")")' \
        | while IFS=$'\t' read -r kind id floating title; do
            [[ -v "seen[$id]" ]] && continue
            seen[$id]=1
            [ "$kind" = win ] || continue
            if [[ "$title" =~ ^emacs-(launcher|windows|power|clipboard|displays|capture)$ ]]; then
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
    "hypr" = rec' ./config/hypr;
    "quickshell/bar" = rec' ./config/quickshell/bar;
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
    quickshell = graphicalUnit "Quickshell bar" "${pkgs.quickshell}/bin/quickshell -c bar" {
      Service.Environment = [ "PATH=${path}" "QT_QPA_PLATFORMTHEME=gtk3" ];
      Service.Restart = "always";
    };
    mako = graphicalUnit "Mako notification daemon" "${pkgs.mako}/bin/mako" {
      Service.Restart = "always";
    };
    niriusd = graphicalUnit "nirius daemon" "${pkgs-unstable.nirius}/bin/niriusd" {
      Service.Restart = "always";
    };
    space-history = graphicalUnit "niri focus history" "%h/.local/bin/space watch" {
      Service.Restart = "always";
    };
    autofloat = graphicalUnit "Float new niri windows" "${autofloat}/bin/niri-autofloat" {
      Service.Restart = "always";
    };
    noctalia = graphicalUnit "Noctalia shell" "${pkgs-unstable.noctalia}/bin/noctalia" {
      Unit.X-SwitchMethod = "keep-old";
      Service.Environment = [ "PATH=${pkgs.python3.withPackages (p: [ p.pillow ])}/bin:${path}" ];
      Service.Restart = "always";
    };
    wl-clip-persist = graphicalUnit "Keep clipboard after the source exits" "${pkgs.wl-clip-persist}/bin/wl-clip-persist --clipboard regular" { };
    hyprpolkitagent = graphicalUnit "Polkit authentication agent" "${pkgs.hyprpolkitagent}/libexec/hyprpolkitagent" { };
    cliphist = graphicalUnit "Clipboard history" "${pkgs.wl-clipboard}/bin/wl-paste --type text --watch ${pkgs.cliphist}/bin/cliphist -max-items 500 store" { };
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
