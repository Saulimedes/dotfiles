{ pkgs, ... }:
{
  programs.steam.enable = true;
  programs.localsend.enable = true;

  systemd.services.flatpak-apps = {
    description = "Install Flatpak apps";
    wantedBy = [ "multi-user.target" ];
    wants = [ "network-online.target" ];
    after = [ "network-online.target" ];
    path = [ pkgs.flatpak ];
    serviceConfig.Type = "oneshot";
    script = ''
      flatpak remote-add --system --if-not-exists flathub https://dl.flathub.org/repo/flathub.flatpakrepo
      flatpak install --system --noninteractive --or-update flathub com.valvesoftware.SteamLink
    '';
  };

  environment.systemPackages = with pkgs; [
    libreoffice-fresh
    krita
    obs-studio
    jellyfin-mpv-shim
    cinny-desktop
    opencode
    grc
    ollama
    i2pd
    podman-compose
    texliveMedium
  ];
}
