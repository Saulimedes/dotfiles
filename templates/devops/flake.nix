{
  description = "DevOps project: kubernetes + cloud CLIs with an isolated environment";

  inputs = {
    nixpkgs.url = "nixpkgs";
    dotfiles = {
      url = "dotfiles";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    { nixpkgs, dotfiles, ... }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
    in
    {
      devShells.${system}.default = dotfiles.lib.mkProjectShell {
        inherit pkgs;
        name = "devops";
        packages = with pkgs; [
          kubectl
          kubernetes-helm
          kustomize
          k9s
          stern
          fluxcd
          awscli2
          opentofu
          vault
          ansible
          age
          jq
          yq-go
        ];
        # gitEmail = "you@example.org";
        # vaultAddr = "https://vault.example.org";
      };
    };
}
