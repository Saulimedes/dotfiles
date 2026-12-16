{ pkgs, ... }:
{
  programs.labwc.enable = true;
  programs.thunar.enable = true;
  services.tumbler.enable = true;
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
    kanshi
    cliphist
    satty
    imv
    file-roller
    pavucontrol
  ];
}
