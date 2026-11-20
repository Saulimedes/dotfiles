{ config, lib, pkgs, inputs, dotfilesDir, ... }:
let
  theme = import ../theme { inherit pkgs lib; };
in
{
  imports = [
    ./shell.nix
    ./desktop.nix
    ./emacs.nix
    ./projects.nix
  ];

  _module.args = { inherit theme; };

  home.username = "becker";
  home.homeDirectory = "/home/becker";
  home.stateVersion = "26.05";

  home.pointerCursor = {
    package = pkgs.bibata-cursors;
    name = "Bibata-Modern-Classic";
    size = 20;
    x11.enable = true;
    # gtk.enable stays off: the `theme` script owns gtk-{3,4}.0/settings.ini
  };

  home.packages = [
    theme.script
    inputs.psysonic.packages.${pkgs.stdenv.hostPlatform.system}.psysonic
  ] ++ theme.packages;

  # fonts the repo cannot ship (BerkeleyMono, private repo) are picked up from here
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

  # Thunar's (and every GTK file chooser's) sidebar lists GTK bookmarks, not the XDG
  # directories; on other desktops xdg-user-dirs-gtk writes this file, here we do.
  xdg.configFile."gtk-3.0/bookmarks".text = lib.concatMapStrings (d: "file://${config.home.homeDirectory}/${d}\n") [
    "Documents"
    "Downloads"
    "Music"
    "Pictures"
    "Videos"
    "Projects"
    "dotfiles"
  ];

  # Leftovers of the chezmoi era that fight the new setup. hypr-theme (still bound
  # in sessions started before the migration) wrote a hardcoded gtk-3.0/gtk.css and
  # replaced the kitty.conf symlink with a plain file (Home Manager now backs such
  # files up, overwriteBackup); a user gtk.css beats every GTK theme. Runs before Home Manager checks for files in its way.
  home.activation.legacyCleanup = lib.hm.dag.entryBefore [ "checkLinkTargets" ] ''
    rm -f "$HOME/.local/bin/hypr-theme" "$HOME/.cache/hypr-theme-current" "$HOME/.config/gtk-3.0/gtk.css"
  '';

  # config.kdl includes these; niri refuses to start when one is missing
  home.activation.niriIncludes = lib.hm.dag.entryAfter [ "linkGeneration" ] ''
    mkdir -p "$HOME/.config/niri"
    [ -e "$HOME/.config/niri/outputs.kdl" ] || echo "// monitor layout, see Super+P" > "$HOME/.config/niri/outputs.kdl"
  '';

  # a fitting icon for the dotfiles folder in Thunar and file dialogs (gio metadata, not declarative)
  home.activation.dotfilesIcon = lib.hm.dag.entryAfter [ "linkGeneration" ] ''
    ${pkgs.glib}/bin/gio set "${dotfilesDir}" metadata::custom-icon-name folder-git 2>/dev/null || true
  '';

  # (re)point ~/.config/theme/current at this generation's store paths
  home.activation.theme = lib.hm.dag.entryAfter [ "linkGeneration" ] ''
    run ${theme.script}/bin/theme apply || true
  '';

  # BerkeleyMono etc.: best effort, needs the SSH key; never fails activation
  home.activation.privateFonts = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    if [ ! -d "$HOME/.local/share/fonts/.git" ]; then
      GIT_SSH_COMMAND="${pkgs.openssh}/bin/ssh -o BatchMode=yes -o StrictHostKeyChecking=accept-new" \
        ${pkgs.git}/bin/git clone --depth 1 git@github.com:Saulimedes/fonts.git "$HOME/.local/share/fonts" \
        >/dev/null 2>&1 || echo "fonts: private repo not cloned (no SSH access); falling back to JetBrainsMono"
    fi
  '';
}
