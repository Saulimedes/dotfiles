# Glue between NixOS and Home Manager; the user config lives in ./../home.
{
  inputs,
  pkgs-unstable,
  dotfilesDir,
  ...
}:
{
  home-manager = {
    useGlobalPkgs = true;
    useUserPackages = true;
    backupFileExtension = "hm-backup";
    # a stale *.hm-backup from an earlier run must never make activation fail
    overwriteBackup = true;
    extraSpecialArgs = { inherit inputs pkgs-unstable dotfilesDir; };
    users.becker = import ../home;
  };
}
