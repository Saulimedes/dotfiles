{ lib, ... }:
{
  imports = [
    ./hardware-configuration.nix
    ./disko.nix

    ../../modules/desktop.nix
    ../../modules/podman.nix
    ../../modules/vpn.nix
    ../../modules/apps.nix
    ../../modules/syncthing.nix
  ]
  ++ lib.optional (builtins.pathExists ./disk-device.nix) ./disk-device.nix;

  services.openssh.settings.PasswordAuthentication = lib.mkForce true;

  # the EC (ITE IT5571) runs the fan from CPU temperature only, so keep boost in check;
  # the profile persists in /var/lib/power-profiles-daemon, switch with powerprofilesctl
  services.power-profiles-daemon.enable = true;

  home-manager.users.becker.desktop.bar = {
    edge = "top";
    primaryOnly = true;
    output = "HDMI-A-1"; # the wide 4K LG
  };
}
