{
  config,
  lib,
  pkgs,
  ...
}:
let
  path = "/run/current-system/sw/bin:/etc/profiles/per-user/${config.home.username}/bin:%h/.local/bin";
  wallpaper = "%h/.config/theme/current/wallpaper.png";
  lock = "${pkgs.swaylock}/bin/swaylock -f -C ${config.xdg.configHome}/theme/current/swaylock.conf";

  service =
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
    "labwc/rc.xml".source = ./config/labwc/rc.xml;
    "labwc/menu.xml".source = ./config/labwc/menu.xml;
    "labwc/environment".source = ./config/labwc/environment;
    "labwc/autostart".source = ./config/labwc/autostart;
    "labwc/shutdown".source = ./config/labwc/shutdown;
    "sfwbar/sfwbar.config".source = ./config/sfwbar/sfwbar.config;
    "sfwbar/battery.widget".source = ./config/sfwbar/battery.widget;
    "fuzzel/fuzzel.ini".text = ''
      include=${config.xdg.configHome}/theme/current/fuzzel.ini
      [main]
      font=sans-serif:size=11
      dpi-aware=no
      width=65
      lines=16
      icons-enabled=yes
      image-size-ratio=1
      prompt="> "
      horizontal-pad=8
      vertical-pad=4
      [border]
      radius=0
      width=1
    '';
    "mako/config".text = ''
      font=sans-serif 11
      border-size=2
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
    sfwbar = service "Panel" "${pkgs.sfwbar}/bin/sfwbar" { };
    mako = service "Notification daemon" "${pkgs.mako}/bin/mako" { };
    swaybg = service "Wallpaper" "${pkgs.swaybg}/bin/swaybg -m fill -i ${wallpaper}" { };
    swayidle =
      service "Idle and lock"
        "${pkgs.swayidle}/bin/swayidle -w timeout 600 '${lock}' before-sleep '${lock}' lock '${lock}'"
        { };
    cliphist =
      service "Clipboard history"
        "${pkgs.wl-clipboard}/bin/wl-paste --watch ${pkgs.cliphist}/bin/cliphist store"
        { };
    kanshi = service "Display profiles" "${pkgs.kanshi}/bin/kanshi" {
      Unit.ConditionPathExists = "%h/.config/kanshi/config";
    };
    hyprpolkitagent = service "Polkit agent" "${pkgs.hyprpolkitagent}/libexec/hyprpolkitagent" { };
  };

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
