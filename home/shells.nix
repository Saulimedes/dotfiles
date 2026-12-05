{ config, lib, pkgs, ... }:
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
  };

  abbrs = {
    g = "git";
    gdc = "git diff --cached";
    gdf = "git diff --name-only";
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
    nrs = "sudo nixos-rebuild switch --flake ~/dotfiles";
    nrb = "nix run ~/dotfiles#build";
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

  nuInit = pkgs.runCommand "nu-init" { } ''
    mkdir $out
    ${pkgs.starship}/bin/starship init nu > $out/starship.nu
    ${pkgs.zoxide}/bin/zoxide init --cmd cd nushell > $out/zoxide.nu
    HOME=$TMPDIR ${pkgs.atuin}/bin/atuin init nu --disable-up-arrow > $out/atuin.nu
    ${pkgs.carapace}/bin/carapace _carapace nushell | grep -v homeless-shelter > $out/carapace.nu
  '';
in
{
  home.packages = [ pkgs.carapace ];

  programs.zsh = {
    enable = true;
    dotDir = "${config.xdg.configHome}/zsh";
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
      bindkey -e
      eval "$(${pkgs.zoxide}/bin/zoxide init --cmd cd zsh)"
      eval "$(${pkgs.direnv}/bin/direnv hook zsh)"
      eval "$(${pkgs.starship}/bin/starship init zsh)"
      source <(${pkgs.fzf}/bin/fzf --zsh)
      eval "$(${pkgs.atuin}/bin/atuin init zsh --disable-up-arrow)"
      mcd() { mkdir -p "$1" && cd "$1"; }
    '';
  };

  programs.nushell = {
    enable = true;
    shellAliases = removeAttrs aliases [ "cp" "mv" "mkdir" ] // abbrs;
    environmentVariables = env // {
      RIPGREP_CONFIG_PATH = lib.hm.nushell.mkNushellInline "$env.HOME | path join .config/ripgrep/ripgreprc";
      SSH_AUTH_SOCK = lib.hm.nushell.mkNushellInline "$env.XDG_RUNTIME_DIR | path join gnupg/S.gpg-agent.ssh";
    };
    settings = {
      show_banner = false;
      edit_mode = "emacs";
      history.file_format = "sqlite";
      completions.algorithm = "fuzzy";
    };
    extraConfig = ''
      $env.PATH = ($env.PATH | split row (char esep) | prepend [($env.HOME | path join .local/bin) ($env.HOME | path join .krew/bin) ($env.HOME | path join .cargo/bin)] | uniq)
      $env.config.hooks.env_change.PWD = ($env.config.hooks.env_change.PWD? | default [] | append {||
        if (which direnv | is-empty) { return }
        direnv export json | from json | default {} | load-env
      })
      source ${nuInit}/starship.nu
      source ${nuInit}/zoxide.nu
      source ${nuInit}/atuin.nu
      source ${nuInit}/carapace.nu
      def --env mcd [dir: path] { mkdir $dir; cd $dir }
    '';
  };
}
