{ config, lib, pkgs, dotfilesDir, ... }:
let
  link = path: config.lib.file.mkOutOfStoreSymlink "${dotfilesDir}/${path}";
  rec' = source: {
    inherit source;
    recursive = true;
  };

  # Written once, then owned by the program (it rewrites its own config).
  seed = name: src: ''
    if [ ! -e "$HOME/.config/${name}" ]; then
      run install -D -m644 ${src} "$HOME/.config/${name}"
    fi
  '';

  # name/email stay out of the (public) repo: one untracked file feeds git and jj
  identityScript = pkgs.writeShellApplication {
    name = "identity-setup";
    text = ''
      read -rp "Full name: " name
      read -rp "Email: " email
      mkdir -p ~/.config/git ~/.config/jj/conf.d
      printf '[user]\n  name = %s\n  email = %s\n' "$name" "$email" > ~/.config/git/identity
      printf '[user]\nname = "%s"\nemail = "%s"\n' "$name" "$email" > ~/.config/jj/conf.d/identity.toml
      echo "identity written"
    '';
  };

  tmuxPlugins = with pkgs.tmuxPlugins; [
    yank
    online-status
    open
    copycat
    resurrect
  ];
in
{
  home.packages = [
    pkgs.grc
    identityScript
  ];

  # --- static config (files that are plain text and need no Nix) -------------
  xdg.configFile = {
    "atuin" = rec' ./config/atuin;
    "bat" = rec' ./config/bat;
    "containers" = rec' ./config/containers;
    "eza" = rec' ./config/eza;
    "fastfetch" = rec' ./config/fastfetch;
    "ghostty" = rec' ./config/ghostty;
    "git/config".source = ./config/git/config;
    "git/ignore".source = ./config/git/ignore;
    "jj/config.toml".source = ./config/jj/config.toml;
    "kitty" = rec' ./config/kitty;
    "mpv" = rec' ./config/mpv;
    "opencode" = rec' ./config/opencode;
    "agents" = rec' ./config/agents;
    "ripgrep" = rec' ./config/ripgrep;
    "starship.toml".source = ./config/starship.toml;
    "tealdeer" = rec' ./config/tealdeer;
    "yt-dlp" = rec' ./config/yt-dlp;
    "k9s/skins" = rec' ./config/k9s/skins;
    "xkb" = rec' ./config/xkb;

    # nvim bootstraps lazy.nvim and writes lazy-lock.json: edit in place
    "nvim".source = link "home/config/nvim";

    "fish/conf.d" = rec' ./config/fish/conf.d;
    "fish/functions" = rec' ./config/fish/functions;
    "fish/completions" = rec' ./config/fish/completions;

    "tmux/tmux.conf".text =
      builtins.readFile ./config/tmux.conf
      + lib.concatMapStrings (p: "run-shell ${p.rtp}\n") tmuxPlugins;
  };

  home.file = {
    ".XCompose".source = ./config/XCompose;
    ".ssh/config".source = ./config/ssh-config;
    ".local/bin" = rec' ./bin;
  };

  # fish: HM owns config.fish (nix env plumbing, plugins); our file is appended
  programs.fish = {
    enable = true;
    shellInit = builtins.readFile ./config/fish/config.fish;
    plugins = [
      { name = "autopair"; src = pkgs.fishPlugins.autopair.src; }
      { name = "forgit"; src = pkgs.fishPlugins.forgit.src; }
    ];
  };

  # one-time migration from the old chezmoi prompt, else remind
  home.activation.identity = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    if [ ! -f "$HOME/.config/git/identity" ]; then
      old="$HOME/.config/chezmoi/chezmoi.toml"
      if [ -f "$old" ]; then
        n=$(sed -n 's/^ *name *= *"\(.*\)"/\1/p' "$old")
        e=$(sed -n 's/^ *email *= *"\(.*\)"/\1/p' "$old")
        run mkdir -p "$HOME/.config/git" "$HOME/.config/jj/conf.d"
        printf '[user]\n  name = %s\n  email = %s\n' "$n" "$e" > "$HOME/.config/git/identity"
        printf '[user]\nname = "%s"\nemail = "%s"\n' "$n" "$e" > "$HOME/.config/jj/conf.d/identity.toml"
      else
        echo "git identity missing: run identity-setup"
      fi
    fi
  '';

  home.activation.seedConfigs = lib.hm.dag.entryAfter [ "writeBoundary" ] (
    seed "btop/btop.conf" ./config/btop/create_btop.conf
    + seed "k9s/config.yaml" ./config/k9s/create_config.yaml
  );
}
