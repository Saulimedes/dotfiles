# `project-new DIR [template]`: per-project environment with its own SSH key,
# GPG home, pass store and kube/AWS/OCI/Azure/GCP/Vault state (see lib/project.nix).
{ pkgs, ... }:
{
  home.packages = [
    (pkgs.writeShellApplication {
      name = "project-new";
      runtimeInputs = with pkgs; [
        git
        openssh
        direnv
        nix
      ];
      text = ''
        dir=''${1:?usage: project-new DIR [project|devops]}
        tpl=''${2:-project}
        mkdir -p "$dir"
        cd "$dir"
        [ -d .git ] || git init -q
        nix flake init -t "dotfiles#$tpl"
        mkdir -p .ssh .gnupg pass .aws .kube .oci
        chmod 700 .ssh .gnupg
        if [ ! -f .ssh/id_ed25519 ]; then
          ssh-keygen -q -t ed25519 -N "" -C "$(basename "$PWD")" -f .ssh/id_ed25519
          echo "public key (add it where this project needs access):"
          cat .ssh/id_ed25519.pub
        fi
        git add -N flake.nix .envrc .gitignore 2>/dev/null || true
        direnv allow .
        echo "ready: drop kubeconfigs into .kube/, AWS credentials into .aws/, edit flake.nix packages"
      '';
    })
  ];
}
