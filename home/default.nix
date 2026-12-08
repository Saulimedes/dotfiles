{ config, lib, pkgs, pkgs-unstable, inputs, dotfilesDir, ... }:
let
  theme = import ../theme {
    inherit pkgs lib;
    inherit (pkgs-unstable) noctalia;
  };
in
{
  imports = [
    ./shell.nix
    ./shells.nix
    ./desktop.nix
    ./noctalia.nix
    ./wayfire.nix
    ./pila.nix
    ./emacs.nix
    ./projects.nix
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
    inputs.psysonic.packages.${pkgs.stdenv.hostPlatform.system}.psysonic
    (pkgs.callPackage ../theme/extra-cursors.nix { })
  ] ++ theme.packages;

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

  xdg.configFile."gtk-3.0/bookmarks".text = lib.concatMapStrings (d: "file://${config.home.homeDirectory}/${d}\n") [
    "Documents"
    "Downloads"
    "Music"
    "Pictures"
    "Videos"
    "Projects"
    "dotfiles"
  ];

  home.activation.legacyCleanup = lib.hm.dag.entryBefore [ "checkLinkTargets" ] ''
    rm -f "$HOME/.local/bin/hypr-theme" "$HOME/.cache/hypr-theme-current" "$HOME/.config/gtk-3.0/gtk.css"
  '';

  home.activation.niriIncludes = lib.hm.dag.entryAfter [ "linkGeneration" ] ''
    mkdir -p "$HOME/.config/niri"
    [ -e "$HOME/.config/niri/outputs.kdl" ] || echo "// monitor layout, see Super+P" > "$HOME/.config/niri/outputs.kdl"
  '';

  home.activation.dotfilesIcon = lib.hm.dag.entryAfter [ "linkGeneration" ] ''
    ${pkgs.glib}/bin/gio set "${dotfilesDir}" metadata::custom-icon-name folder-git 2>/dev/null || true
  '';

  home.activation.theme = lib.hm.dag.entryAfter [ "linkGeneration" ] ''
    run ${theme.script}/bin/theme apply || true
  '';

  home.activation.privateFonts = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    if [ ! -d "$HOME/.local/share/fonts/.git" ]; then
      GIT_SSH_COMMAND="${pkgs.openssh}/bin/ssh -o BatchMode=yes -o StrictHostKeyChecking=accept-new" \
        ${pkgs.git}/bin/git clone --depth 1 git@github.com:Saulimedes/fonts.git "$HOME/.local/share/fonts" \
        >/dev/null 2>&1 || echo "fonts: private repo not cloned (no SSH access); falling back to JetBrainsMono"
    fi
  '';
}
