{ pkgs, ... }:
let
  start = pkgs.writeShellScript "lxqt-labwc" ''
    export XDG_CONFIG_DIRS="''${XDG_CONFIG_DIRS:-/etc/xdg}:/run/current-system/sw/share"
    exec ${pkgs.lxqt.lxqt-wayland-session}/bin/startlxqtwayland
  '';
  session = pkgs.writeTextFile {
    name = "lxqt-labwc-session";
    destination = "/share/wayland-sessions/lxqt-wayland.desktop";
    text = ''
      [Desktop Entry]
      Type=Application
      Name=LXQt (labwc)
      Exec=${start}
      DesktopNames=LXQt
    '';
    passthru.providedSessions = [ "lxqt-wayland" ];
  };
in
{
  programs.labwc.enable = true;
  qt = {
    enable = true;
    platformTheme = "lxqt";
  };
  services.displayManager.sessionPackages = [ session ];
  environment.systemPackages =
    pkgs.lxqt.preRequisitePackages
    ++ pkgs.lxqt.corePackages
    ++ pkgs.lib.remove pkgs.xscreensaver pkgs.lxqt.optionalPackages
    ++ [
      pkgs.swaylock
      pkgs.swayidle
      pkgs.kdePackages.qttools
    ];
  environment.pathsToLink = [ "/share" ];
  security.pam.services.swaylock = { };
  xdg.portal.lxqt.enable = true;
  xdg.portal.wlr.enable = true;
  xdg.portal.config.lxqt = {
    "org.freedesktop.impl.portal.ScreenCast" = "wlr";
    "org.freedesktop.impl.portal.Screenshot" = "wlr";
    default = [
      "lxqt"
      "gtk"
    ];
  };
}
