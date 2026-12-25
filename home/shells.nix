{
  config,
  lib,
  pkgs,
  pkgs-unstable,
  ...
}:
let
  aliases = {
    cp = "cp -airv";
    cat = "bat";
    mkdir = "mkdir -p";
    mv = "mv -iv";
    ln = "ln -vi";
    la = "eza -a --group-directories-first";
    ll = "eza -la --group-directories-first --icons";
    l = "eza -la --group-directories-first --icons";
    lg = "eza -l --group-directories-first --ignore-glob=.git --icons";
    lt = "eza -T --group-directories-first --level=4";
    getip = "curl -s -4 ifconfig.me";
    getip6 = "curl -s -6 ifconfig.me";
    docker = "podman";
    ff = "fastfetch";
    ngc = "sudo nix-collect-garbage --delete-older-than 14d; nix-collect-garbage --delete-older-than 14d";
  };

  abbrs = {
    g = "git";
    gdc = "git diff --cached";
    gdf = "git diff --name-only";
    gc = "git commit -m \"%\"";
    gf = "git fetch";
    gm = "git merge";
    gp = "git pull";
    gpx = "git push";
    gr = "git restore";
    grb = "git rebase";
    gl = "git log";
    gs = "git status";
    k = "kubectl";
    ka = "kubectl apply -f";
    kd = "kubectl describe";
    kde = "kubectl delete";
    kg = "kubectl get";
    kgp = "kubectl get pod";
    kgs = "kubectl get service";
    kl = "kubectl logs -f";
    nrs = "sudo nixos-rebuild switch --flake ~/nixfiles";
    nrb = "nix run ~/nixfiles#build";
    th = "theme";
    tht = "theme toggle";
    rsc = "rsync -avz --progress";
    s = "sudo";
    se = "sudoedit";
  };

  env = {
    EDITOR = "emacsclient -t -a ''";
    VISUAL = "emacsclient -c -a ''";
    ALTERNATE_EDITOR = "";
    SUDO_EDITOR = "emacsclient -t";
    RIPGREP_CONFIG_PATH = "$HOME/.config/ripgrep/ripgreprc";
    FZF_DEFAULT_COMMAND = "rg --files --follow --no-messages";
    FZF_DEFAULT_OPTS = "--height 40% --layout=reverse --color=fg:7,bg:-1,hl:4,fg+:7,bg+:-1,hl+:4";
  };

in
{

  programs.zsh = {
    enable = true;
    dotDir = "${config.xdg.configHome}/zsh";
    autocd = true;
    autosuggestion.enable = true;
    syntaxHighlighting.enable = true;
    history = {
      size = 100000;
      save = 100000;
      ignoreDups = true;
      share = true;
    };
    shellAliases = aliases;
    zsh-abbr = {
      enable = true;
      abbreviations = abbrs;
    };
    sessionVariables = env;
    initContent = ''
      export SSH_AUTH_SOCK="''${XDG_RUNTIME_DIR:-/run/user/$(id -u)}/gnupg/S.gpg-agent.ssh"
      [ -z "$CLAUDECODE" ] && export GPG_TTY=$(tty)
      path=($HOME/.local/bin $HOME/.krew/bin $HOME/.cargo/bin $path)
      ABBR_SET_EXPANSION_CURSOR=1 # cursor lands on %
      bindkey -e
      eval "$(${pkgs.zoxide}/bin/zoxide init --cmd cd zsh)"
      eval "$(${pkgs.direnv}/bin/direnv hook zsh)"
      eval "$(${pkgs.starship}/bin/starship init zsh)"
      source <(${pkgs.fzf}/bin/fzf --zsh)
      eval "$(${pkgs-unstable.atuin}/bin/atuin init zsh --disable-up-arrow)"
      mcd() { mkdir -p "$1" && cd "$1"; }
      source ${pkgs.grc}/etc/grc.zsh
      source ${./config/zsh/ai.zsh}
      source ${./config/zsh/tmuxpane-suggest.zsh}
      ZSH_AUTOSUGGEST_STRATEGY=(history tmuxpane)
    '';
  };

}
