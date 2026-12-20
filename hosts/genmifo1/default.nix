{ ... }:
{
  imports = [
    ./hardware-configuration.nix

    ../../modules/desktop.nix
    ../../modules/podman.nix
    ../../modules/vpn.nix
    ../../modules/apps.nix
    ../../modules/shares.nix
    ../../modules/syncthing.nix
  ];
}
