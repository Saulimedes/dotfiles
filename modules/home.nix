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
    overwriteBackup = true;
    extraSpecialArgs = { inherit inputs pkgs-unstable dotfilesDir; };
    users.becker = import ../home;
  };
}
