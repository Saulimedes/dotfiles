{
  description = "NixOS machines (notipa1, genmifo1), home config and per-project environments";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";
    nixpkgs-unstable.url = "github:NixOS/nixpkgs/nixos-unstable";
    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    home-manager = {
      url = "github:nix-community/home-manager/release-26.05";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    claude-code-ide-el = {
      url = "github:manzaltu/claude-code-ide.el";
      flake = false;
    };
    scan-mode = {
      url = "github:PeterMosmans/scan-mode";
      flake = false;
    };

    psysonic.url = "github:Psysonic/psysonic?ref=release";
    pila = {
      url = "github:igalmarino/pila";
      inputs.nixpkgs.follows = "nixpkgs-unstable";
    };
    ewm = {
      url = "git+https://codeberg.org/ezemtsov/ewm";
      inputs.nixpkgs.follows = "nixpkgs-unstable";
    };
    luciole = {
      url = "github:noctalia-dev/luciole";
      inputs.nixpkgs.follows = "nixpkgs-unstable";
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      nixpkgs-unstable,
      disko,
      home-manager,
      ...
    }@inputs:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
      lib = nixpkgs.lib;

      dotfilesDir = "/home/becker/dotfiles";

      mkHost =
        hostname:
        {
          system ? "x86_64-linux",
          extraModules ? [ ],
        }:
        nixpkgs.lib.nixosSystem {
          inherit system;
          specialArgs = {
            inherit inputs hostname dotfilesDir;
            pkgs-unstable = import nixpkgs-unstable {
              inherit system;
              config.allowUnfree = true;
            };
          };
          modules = [
            disko.nixosModules.disko
            home-manager.nixosModules.home-manager
            ./modules/base.nix
            ./modules/users.nix
            ./modules/home.nix
            ./hosts/${hostname}
          ]
          ++ extraModules;
        };
    in
    {
      nixosConfigurations = {
        notipa1 = mkHost "notipa1" { };
        genmifo1 = mkHost "genmifo1" { };
      };

      lib.mkProjectShell = args: import ./lib/project.nix { pkgs = args.pkgs; } (builtins.removeAttrs args [ "pkgs" ]);

      templates = {
        project = {
          path = ./templates/project;
          description = "Project with isolated SSH/GPG/cloud credentials";
        };
        devops = {
          path = ./templates/devops;
          description = "Kubernetes + cloud CLIs with isolated credentials";
        };
      };

      devShells.${system}.default = pkgs.mkShell {
        packages = with pkgs; [
          nixfmt
          nil
          statix
          deadnix
        ];
      };

      formatter.${system} = pkgs.nixfmt;

      apps.${system} = {
        build = {
          type = "app";
          program = "${pkgs.writeShellScript "build" ''
            host=''${1:-$(hostname)}
            exec nix build --no-link --print-out-paths ".#nixosConfigurations.$host.config.system.build.toplevel"
          ''}";
        };
        update = {
          type = "app";
          program = "${pkgs.writeShellScript "update" ''
            set -e
            host=$(hostname)
            sudo nixos-rebuild switch --flake ".#$host"
            sudo nix-collect-garbage --delete-older-than 21d
            echo "[*] $host rebuilt and garbage collected."
          ''}";
        };
      };
    };
}
