{
  config,
  lib,
  pkgs,
  pkgs-unstable,
  inputs,
  dotfilesDir,
  ...
}:
let
  theme = import ../theme { inherit pkgs lib; };
in
{
  imports = [
    ./shell.nix
    ./shells.nix
    ./desktop.nix
    ./emacs.nix
    ./projects.nix
    ./secrets.nix
    ./kando.nix
  ];

  _module.args = { inherit theme; };

  home.username = "becker";
  home.homeDirectory = "/home/becker";
  home.stateVersion = "26.05";

  home.pointerCursor = {
    package = pkgs.callPackage ../theme/thedot-cursor.nix { };
    name = "TheDot-Light";
    size = 20;
    x11.enable = true;
  };

  home.packages = [
    theme.script
    (pkgs.symlinkJoin {
      name = "psysonic";
      paths = [ inputs.psysonic.packages.${pkgs.stdenv.hostPlatform.system}.psysonic ];
      nativeBuildInputs = [ pkgs.makeWrapper ];
      postBuild = ''
        wrapProgram $out/bin/psysonic --set PSYSONIC_PALETTE_FILE ${config.xdg.configHome}/theme/colors.toml \
          --set XDG_CURRENT_DESKTOP labwc:openbox
      '';
    })
    (pkgs.callPackage ../theme/extra-cursors.nix { })
  ]
  ++ theme.packages;

  fonts.fontconfig.enable = true;

  xdg.userDirs = {
    enable = true;
    createDirectories = true;
    desktop = "${config.home.homeDirectory}/Desktop";
    download = "${config.home.homeDirectory}/Downloads";
    documents = "${config.home.homeDirectory}/Documents";
    music = "${config.home.homeDirectory}/Music";
    pictures = "${config.home.homeDirectory}/Pictures";
    videos = "${config.home.homeDirectory}/Videos";
    templates = "${config.home.homeDirectory}/Templates";
    publicShare = "${config.home.homeDirectory}/Public";
    extraConfig.PROJECTS = "${config.home.homeDirectory}/Projects";
  };

  xdg.configFile."gtk-3.0/bookmarks".text =
    lib.concatMapStrings (d: "file://${config.home.homeDirectory}/${d}\n")
      [
        "Documents"
        "Downloads"
        "Music"
        "Pictures"
        "Videos"
        "Projects"
        "nixfiles"
      ];

  home.activation.dotfilesIcon = lib.hm.dag.entryAfter [ "linkGeneration" ] ''
    ${pkgs.glib}/bin/gio set "${dotfilesDir}" metadata::custom-icon-name folder-git 2>/dev/null || true
  '';

  home.activation.theme = lib.hm.dag.entryAfter [ "linkGeneration" ] ''
    run ${theme.script}/bin/theme apply || true
  '';

  # clone once; syncing stays manual
  home.activation.privateNotes = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    if [ ! -d "$HOME/Documents/org/.git" ]; then
      SSH_AUTH_SOCK="''${XDG_RUNTIME_DIR:-/run/user/$(id -u)}/gnupg/S.gpg-agent.ssh" \
      GIT_SSH_COMMAND="${pkgs.openssh}/bin/ssh -o BatchMode=yes -o StrictHostKeyChecking=accept-new" \
        ${pkgs.git}/bin/git clone git@github.com:Saulimedes/org.git "$HOME/Documents/org" \
        >/dev/null 2>&1 || echo "notes: private repo not cloned (no SSH access, or directory not empty)"
    fi
  '';

  home.activation.privateFonts = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    if [ ! -d "$HOME/.local/share/fonts/.git" ]; then
      GIT_SSH_COMMAND="${pkgs.openssh}/bin/ssh -o BatchMode=yes -o StrictHostKeyChecking=accept-new" \
        ${pkgs.git}/bin/git clone --depth 1 git@github.com:Saulimedes/fonts.git "$HOME/.local/share/fonts" \
        >/dev/null 2>&1 || echo "fonts: private repo not cloned (no SSH access); falling back to JetBrainsMono"
    fi
  '';
}
