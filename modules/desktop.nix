{
  config,
  lib,
  pkgs,
  inputs,
  pkgs-unstable,
  ...
}:
let
  pila = inputs.pila.packages.${pkgs.stdenv.hostPlatform.system}.pila;
  greeter = pkgs-unstable.noctalia-greeter;
  cursor = pkgs.callPackage ../theme/thedot-cursor.nix { };
  greeterConfig = (pkgs.formats.toml { }).generate "greeter.toml" {
    keyboard = { inherit (config.services.xserver.xkb) layout variant options; };
    cursor = {
      theme = "TheDot-Light";
      size = 24;
      path = "${cursor}/share/icons";
    };
  };
in
{
  imports = [
    "${inputs.nixpkgs-unstable}/nixos/modules/programs/wayland/umbriel.nix"
    inputs.ewm.nixosModules.default
  ];

  programs.niri.enable = true;
  services.displayManager.sessionPackages = [ pila ];
  systemd.packages = [ pila ];
  programs.labwc.enable = true;
  programs.wayfire.enable = true;
  programs.umbriel = {
    enable = true;
    package = pkgs-unstable.umbriel;
    portalPackage = pkgs-unstable.xdg-desktop-portal-umbriel;
  };
  programs.ewm = {
    enable = true;
    ewmPackage = pkgs-unstable.callPackage "${inputs.ewm}/nix/default.nix" { emacsPackage = pkgs-unstable.emacs-pgtk; };
    emacsPackage = import ../home/emacs-package.nix { inherit lib pkgs-unstable inputs; } [ config.programs.ewm.ewmPackage ];
  };

  services.greetd = {
    enable = true;
    settings.default_session.command = lib.concatStringsSep " " [
      "${pkgs.coreutils}/bin/env"
      "XDG_DATA_DIRS=${config.services.displayManager.sessionData.desktops}/share:/run/current-system/sw/share"
      "${greeter}/bin/noctalia-greeter-session"
    ];
  };
  systemd.tmpfiles.settings."10-noctalia-greeter" = {
    "/var/lib/noctalia-greeter".d = {
      user = "greeter";
      group = "greeter";
      mode = "0750";
    };
    "/var/lib/noctalia-greeter/greeter.toml"."L+".argument = "${greeterConfig}";
  };
  services.accounts-daemon.enable = true;
  security.polkit.enable = true;


  security.rtkit.enable = true;
  services.pipewire = {
    enable = true;
    alsa.enable = true;
    pulse.enable = true;
    wireplumber.enable = true;
  };
  hardware.bluetooth = {
    enable = true;
    powerOnBoot = false;
  };
  services.blueman.enable = true;

  xdg.portal.extraPortals = [ pkgs.xdg-desktop-portal-gtk pila ];
  services.flatpak.enable = true;
  programs.dconf.enable = true; # theme switching writes GTK/portal settings here

  xdg.mime.defaultApplications = {
    "text/plain" = "emacsclient.desktop";
    "text/markdown" = "emacsclient.desktop";
    "application/json" = "emacsclient.desktop";
    "application/x-shellscript" = "emacsclient.desktop";
    "x-scheme-handler/http" = "brave-origin.desktop";
    "x-scheme-handler/https" = "brave-origin.desktop";
    "text/html" = "brave-origin.desktop";
    "inode/directory" = "dev.noctalia.luciole.desktop";
  };

  environment.sessionVariables = {
    NIXOS_OZONE_WL = "1";
    MOZ_ENABLE_WAYLAND = "1";
    QT_QPA_PLATFORM = "wayland;xcb";
    SDL_VIDEODRIVER = "wayland";
  };

  programs.nm-applet = {
    enable = true;
    indicator = true;
  };

  fonts = {
    enableDefaultPackages = true;
    packages = with pkgs; [
      noto-fonts
      noto-fonts-cjk-sans
      noto-fonts-color-emoji
      liberation_ttf
      fira-code
      jetbrains-mono
      nerd-fonts.jetbrains-mono
      nerd-fonts.symbols-only
      inter
    ];
    fontconfig.defaultFonts = {
      monospace = [
        "BerkeleyMono Nerd Font"
        "JetBrainsMono Nerd Font"
      ];
      sansSerif = [ "Noto Sans" ];
      serif = [ "Noto Serif" ];
      emoji = [ "Noto Color Emoji" ];
    };
  };

  environment.systemPackages = with pkgs; [
    greeter
    xwayland-satellite # niri starts it on demand for X11 apps
    mako
    wl-clipboard
    wlrctl
    wlr-randr
    grim
    slurp
    brightnessctl
    playerctl
    wev
    glib
    libnotify
    pavucontrol
    wiremix
    networkmanagerapplet
    pa_applet

    inputs.luciole.packages.${pkgs.stdenv.hostPlatform.system}.default

    kitty
    ghostty
    brave-origin
    telegram-desktop
    session-desktop
  ];
}
