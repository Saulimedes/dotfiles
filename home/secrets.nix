{ pkgs, pkgs-unstable, ... }:
{
  home.packages = [
    pkgs-unstable.secretspec
    pkgs.bitwarden-cli
  ];

  xdg.configFile."secretspec/config.toml".source = (pkgs.formats.toml { }).generate "config.toml" {
    defaults = {
      provider = "bw://";
      profile = "default";
    };
  };

  programs.zsh.initContent = ''
    bwu() { local s; s=$(bw unlock --raw) && export BW_SESSION=$s; }
    bwl() { bw lock; unset BW_SESSION; }
  '';
}
