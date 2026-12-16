{
  pkgs,
  ...
}:
let
  cursor = pkgs.callPackage ../theme/thedot-cursor.nix { };
in
{
  imports = [ ./lxqt.nix ];

  services.displayManager = {
    defaultSession = "lxqt-wayland";
    sddm = {
      enable = true;
      wayland.enable = true;
      settings.Theme = {
        CursorTheme = "TheDot-Light";
        CursorSize = 24;
      };
    };
  };
  services.gnome.gnome-keyring.enable = true;
  security.pam.services.sddm.enableGnomeKeyring = true;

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

  xdg.portal.extraPortals = [ pkgs.xdg-desktop-portal-gtk ];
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
    "inode/directory" = "pcmanfm-qt.desktop";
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
    wl-clipboard
    wlr-randr
    wdisplays
    cursor
    grim
    slurp
    brightnessctl
    playerctl
    wev
    glib
    libnotify
    wiremix

    kitty
    ghostty
    brave-origin
    telegram-desktop
    session-desktop
  ];
}
