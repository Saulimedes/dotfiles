{
  description = "Project with an isolated environment (own SSH/GPG/cloud credentials)";

  inputs = {
    nixpkgs.url = "nixpkgs";
    nixfiles = {
      url = "nixfiles";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    { nixpkgs, nixfiles, ... }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
    in
    {
      devShells.${system}.default = nixfiles.lib.mkProjectShell {
        inherit pkgs;
        name = "project";
        packages = with pkgs; [
          # kubectl awscli2 opentofu
        ];
        # gitName = "Your Name";
        # gitEmail = "you@example.org";
        # vaultAddr = "https://vault.example.org";
        # env.FOO = "bar";
      };
    };
}
