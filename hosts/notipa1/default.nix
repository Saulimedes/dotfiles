{ lib, ... }:
{
  services.openssh.settings.PasswordAuthentication = lib.mkForce true;

  imports = [
    ./hardware-configuration.nix
    ./disko.nix

    ../../modules/desktop.nix
    ../../modules/laptop.nix
    ../../modules/podman.nix
    ../../modules/vpn.nix
    ../../modules/apps.nix
    ../../modules/shares.nix
    ../../modules/syncthing.nix
    # ../../modules/pentest.nix
  ]
  ++ lib.optional (builtins.pathExists ./disk-device.nix) ./disk-device.nix;
}
