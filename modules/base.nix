{
  lib,
  pkgs,
  pkgs-unstable,
  inputs,
  hostname,
  dotfilesDir,
  ...
}:
{
  system.stateVersion = "26.05";
  networking.hostName = hostname;

  nix = {
    settings = {
      experimental-features = [
        "nix-command"
        "flakes"
      ];
      trusted-users = [
        "root"
        "@wheel"
      ];
      warn-dirty = false;
      substituters = [ "https://psysonic.cachix.org" ];
      trusted-public-keys = [ "psysonic.cachix.org-1:M9cQyQ7tgvUWOQ5Pyt8ozlMoPLtOZir6MfRuTH9/VYA=" ];
    };
    optimise.automatic = true;
    gc = {
      automatic = true;
      dates = "weekly";
      options = "--delete-older-than 14d";
    };
    registry.nixpkgs.flake = inputs.nixpkgs;
    registry.nixfiles.to = {
      type = "path";
      path = dotfilesDir;
    };
    nixPath = [ "nixpkgs=${inputs.nixpkgs}" ];
  };
  nixpkgs.config.allowUnfree = true;

  boot = {
    loader = {
      systemd-boot = {
        enable = true;
        configurationLimit = 20;
        editor = false;
      };
      efi.canTouchEfiVariables = true;
    };
    initrd.systemd.enable = true;
    kernelPackages = lib.mkDefault pkgs.linuxPackages_latest;
  };
  hardware.enableRedistributableFirmware = true;

  services.xserver.xkb = {
    layout = "us";
    variant = "altgr-weur";
    options = "ctrl:nocaps";
    extraLayouts = {
      eng = {
        description = "English";
        languages = [ "eng" ];
        symbolsFile = ../home/config/xkb/symbols/eng;
      };
      deu = {
        description = "German";
        languages = [ "ger" ];
        symbolsFile = ../home/config/xkb/symbols/deu;
      };
    };
  };
  console = {
    useXkbConfig = true;
    earlySetup = true;
  };

  time.timeZone = "Europe/Berlin";
  i18n = {
    defaultLocale = "en_US.UTF-8";
    extraLocaleSettings = {
      LC_TIME = "de_DE.UTF-8";
      LC_PAPER = "de_DE.UTF-8";
      LC_MEASUREMENT = "de_DE.UTF-8";
      LC_MONETARY = "de_DE.UTF-8";
    };
  };

  # insecure in nixpkgs
  networking.networkmanager = {
    enable = true;
    settings.connectivity = {
      uri = "http://networkcheck.kde.org/";
      response = "OK";
      interval = 300;
    };
    plugins = with pkgs; [
      networkmanager-openvpn
      networkmanager-openconnect
      networkmanager-l2tp
    ];
  };

  services.envfs.enable = true;
  programs.nix-ld.enable = true;

  programs.zsh.enable = true;
  programs.direnv = {
    enable = true;
    nix-direnv.enable = true;
  };
  services.pcscd.enable = true;
  services.udev.packages = [ pkgs.yubikey-personalization ];

  programs.gnupg.agent = {
    enable = true;
    enableSSHSupport = true;
    pinentryPackage = pkgs.pinentry-gnome3;
    settings = {
      pinentry-timeout = 36000;
      allow-loopback-pinentry = "";
      default-cache-ttl = 61200;
      max-cache-ttl = 61200;
      default-cache-ttl-ssh = 61200;
      max-cache-ttl-ssh = 61200;
    };
  };

  security.polkit.enable = true;

  services.fstrim.enable = true;
  services.fwupd.enable = true;
  services.udisks2.enable = true;
  services.gvfs.enable = true;
  zramSwap.enable = true;

  environment.systemPackages = with pkgs; [
    zoxide
    pkgs-unstable.atuin
    starship
    fzf
    bat
    eza
    fd
    ripgrep
    tmux
    neovim
    jq
    yq-go
    tree
    tealdeer

    btop
    fastfetch
    chafa
    ncdu
    duf
    lsof
    strace
    pciutils
    usbutils

    btrfs-progs
    dosfstools
    e2fsprogs
    exfatprogs
    f2fs-tools
    ntfs3g
    squashfsTools
    xfsprogs
    cryptsetup

    zip
    unzip
    p7zip
    unrar

    git
    git-lfs
    git-crypt
    gnupg
    gopass
    pinentry-emacs
    pinentry-gnome3
    yubikey-manager
    paperkey

    curl
    wget
    rsync
    bind
    nmap
    mtr
    tcpdump
    socat
    netcat-openbsd
    whois
    iperf
    inetutils

    mpv
    ffmpeg
    libva-utils
    ffmpegthumbnailer
    mediainfo
    vips
    poppler-utils

    hunspell
    hunspellDicts.en_US
    hunspellDicts.de_DE

    android-tools
    xdg-user-dirs
    xdg-utils
    nixfmt
    nil

    jujutsu
    difftastic
    gh
    glab
    shellcheck
    shfmt

    kubectl
    kubernetes-helm
    kustomize
    k9s
    stern
    fluxcd
    cilium-cli
    argocd
    kubeseal
    krew

    yt-dlp
    opentofu
    awscli2
    age
  ];

  services.tailscale.enable = true;
}
