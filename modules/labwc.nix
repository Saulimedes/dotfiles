{ pkgs, ... }:
{
  programs.labwc.enable = true;
  security.pam.services.swaylock = { };
  xdg.portal.wlr.enable = true;
  environment.systemPackages = with pkgs; [
    sfwbar
    fuzzel
    wofi
    mako
    swaybg
    swaylock
    swayidle
    wlopm
    kanshi
    cliphist
    satty
    imv
    file-roller
    pavucontrol
  ];
}
