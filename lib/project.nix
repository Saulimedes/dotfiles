# Per-project environments: a devShell whose credentials never touch ~.
#
# Everything a project needs to be "someone else" lives under the project root
# (git-ignored): its own SSH key, GPG home, pass store, kube/AWS/OCI/Azure/GCP/
# Vault/Terraform state. Entering the directory (direnv + nix-direnv) switches
# all of it at once; leaving restores the global environment.
{ pkgs }:
{
  name ? "project",
  packages ? [ ],
  gitName ? null,
  gitEmail ? null,
  vaultAddr ? null,
  env ? { },
  shellHook ? "",
}:
let
  # `ssh` and `scp` inside the shell only ever offer this project's key. The
  # global agent is bypassed (IdentityAgent=none) so no other key can leak in.
  sshWrapper = pkgs.writeShellScriptBin "ssh" ''
    exec ${pkgs.openssh}/bin/ssh \
      -o IdentitiesOnly=yes -o IdentityAgent=none \
      -o IdentityFile="$PROJECT_ROOT/.ssh/id_ed25519" \
      -o UserKnownHostsFile="$PROJECT_ROOT/.ssh/known_hosts" \
      ''${PROJECT_SSH_CONFIG:+-F "$PROJECT_SSH_CONFIG"} "$@"
  '';
  exports = pkgs.lib.concatStringsSep "\n" (
    pkgs.lib.mapAttrsToList (k: v: "export ${k}=${pkgs.lib.escapeShellArg v}") env
  );
in
pkgs.mkShell {
  inherit name;
  packages = [
    sshWrapper
    pkgs.openssh
    pkgs.gnupg
    pkgs.pass
  ] ++ packages;
  shellHook = ''
    export PROJECT_ROOT="$PWD"
    export PROJECT_NAME=${pkgs.lib.escapeShellArg name}

    mkdir -p .ssh .gnupg pass .aws .kube .oci .azure .gcloud .terraform.d .vault
    chmod 700 .ssh .gnupg

    # ssh: only this project's key and known_hosts
    [ -f .ssh/config ] && export PROJECT_SSH_CONFIG="$PWD/.ssh/config"
    export GIT_SSH_COMMAND="ssh"

    # gpg / pass
    export GNUPGHOME="$PWD/.gnupg"
    export PASSWORD_STORE_DIR="$PWD/pass"
    if [ ! -f .gnupg/gpg-agent.conf ]; then
      printf 'pinentry-program %s\nallow-loopback-pinentry\ndefault-cache-ttl 61200\nmax-cache-ttl 61200\n' \
        ${pkgs.pinentry-gnome3}/bin/pinentry-gnome3 > .gnupg/gpg-agent.conf
    fi

    # cloud / cluster tooling
    export AWS_SHARED_CREDENTIALS_FILE="$PWD/.aws/credentials"
    export AWS_CONFIG_FILE="$PWD/.aws/config"
    export KUBECONFIG="$PWD/.kube/config"
    export OCI_CONFIG_FILE="$PWD/.oci/config"
    export AZURE_CONFIG_DIR="$PWD/.azure"
    export CLOUDSDK_CONFIG="$PWD/.gcloud"
    export TF_CLI_CONFIG_FILE="$PWD/.terraform.d/terraformrc"
    export TF_DATA_DIR="$PWD/.terraform.d/data"
    export VAULT_CONFIG_PATH="$PWD/.vault"
    ${pkgs.lib.optionalString (vaultAddr != null) "export VAULT_ADDR=${pkgs.lib.escapeShellArg vaultAddr}"}

    # git identity (GIT_CONFIG_GLOBAL stays the user's; only name/email switch)
    ${pkgs.lib.optionalString (gitName != null) ''
      export GIT_AUTHOR_NAME=${pkgs.lib.escapeShellArg gitName}
      export GIT_COMMITTER_NAME=${pkgs.lib.escapeShellArg gitName}
    ''}
    ${pkgs.lib.optionalString (gitEmail != null) ''
      export GIT_AUTHOR_EMAIL=${pkgs.lib.escapeShellArg gitEmail}
      export GIT_COMMITTER_EMAIL=${pkgs.lib.escapeShellArg gitEmail}
    ''}

    ${exports}
    ${shellHook}
  '';
}
