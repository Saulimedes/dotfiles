{ pkgs, ... }:
{
  programs.steam.enable = true;
  programs.localsend.enable = true;

  environment.systemPackages = with pkgs; [
    libreoffice-fresh
    krita
    obs-studio
    jellyfin-mpv-shim
    element-desktop
    opencode
    grc
    ollama
    i2pd
    podman-compose
    texliveMedium
  ];
}
