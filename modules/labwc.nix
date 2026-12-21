{ pkgs, ... }:
{
  programs.labwc.enable = true;
  security.pam.services.swaylock = { };
  xdg.portal.wlr.enable = true;
  environment.systemPackages = with pkgs; [
    sfwbar
    fuzzel
    mako
    swaybg
    swaylock
    swayidle
    wlopm
    wlr-randr
    kanshi
    cliphist
    satty
    imv
    file-roller
    pavucontrol
  ];
}
