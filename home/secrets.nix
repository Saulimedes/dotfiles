{ pkgs, pkgs-unstable, ... }:
{
  home.packages = [
    pkgs-unstable.secretspec
    pkgs.bitwarden-cli
    # project shells set GNUPGHOME, git signing must still find the personal key
    (pkgs.writeShellScriptBin "git-gpg" ''exec env -u GNUPGHOME gpg "$@"'')
    # point gpg at whichever of the YubiKeys is plugged in now
    (pkgs.writeShellScriptBin "yk-switch" ''gpg-connect-agent "scd serialno" "learn --force" /bye >/dev/null && gpg --card-status | grep "^Serial"'')
  ];

  xdg.configFile."secretspec/config.toml".source = (pkgs.formats.toml { }).generate "config.toml" {
    defaults = {
      provider = "bw://";
      profile = "default";
    };
  };

  # go through pcscd so scdaemon and ykman don't fight over the YubiKey
  home.file.".gnupg/scdaemon.conf".text = "disable-ccid\n";

  programs.zsh.initContent = ''
    bwu() { local s; s=$(bw unlock --raw) && export BW_SESSION=$s; }
    bwl() { bw lock; unset BW_SESSION; }
  '';
}
