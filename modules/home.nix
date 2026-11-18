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
    extraSpecialArgs = { inherit inputs pkgs-unstable dotfilesDir; };
    users.becker = import ../home;
  };
}
