# Hyprland session: configs plus every long-running piece as a systemd user unit.
{ config, lib, pkgs, dotfilesDir, ... }:
let
  rec' = source: {
    inherit source;
    recursive = true;
  };
  path = "/run/current-system/sw/bin:/etc/profiles/per-user/${config.home.username}/bin:%h/.local/bin";

  # A unit that lives and dies with the graphical session.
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
    "hypr" = rec' ./config/hypr;
    "waybar" = rec' ./config/waybar;
    # colors come from the theme: include= is re-read by `makoctl reload`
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

  # Hyprland (hyprland.lua) imports its environment into systemd and starts
  # this target; it is what graphical-session.target hangs off.
  systemd.user.targets.hyprland-session = {
    Unit = {
      Description = "Hyprland compositor session";
      BindsTo = [ "graphical-session.target" ];
      Wants = [ "graphical-session-pre.target" ];
      After = [ "graphical-session-pre.target" ];
    };
  };

  systemd.user.services = {
    waybar = graphicalUnit "Waybar" "${pkgs.waybar}/bin/waybar" {
      Service.ExecReload = "${pkgs.coreutils}/bin/kill -SIGUSR2 $MAINPID";
      Service.Restart = "always";
    };
    mako = graphicalUnit "Mako notification daemon" "${pkgs.mako}/bin/mako" {
      Service.Restart = "always";
    };
    # wallpaper generated per theme; `theme` try-restarts this unit to swap it
    swaybg = graphicalUnit "Wallpaper" "${pkgs.swaybg}/bin/swaybg -m fill -i %h/.config/theme/current/wallpaper.png" {
      Service.Restart = "always";
    };
    hypridle = graphicalUnit "Hypridle" "${pkgs.hypridle}/bin/hypridle" { };
    wl-clip-persist = graphicalUnit "Keep clipboard after the source exits" "${pkgs.wl-clip-persist}/bin/wl-clip-persist --clipboard regular" { };
    hyprpolkitagent = graphicalUnit "Hyprland polkit authentication agent" "${pkgs.hyprpolkitagent}/libexec/hyprpolkitagent" { };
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
