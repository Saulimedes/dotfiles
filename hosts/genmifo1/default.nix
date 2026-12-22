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

  # quieter fan
  services.power-profiles-daemon.enable = true;

  home-manager.users.becker.desktop.bar = {
    edge = "top";
    primaryOnly = true;
    output = "HDMI-A-1"; # the wide 4K LG
  };
}
