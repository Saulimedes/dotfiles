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
  link = path: config.lib.file.mkOutOfStoreSymlink "${dotfilesDir}/${path}";

  emacsPackage = import ./emacs-package.nix { inherit lib pkgs-unstable inputs; } [ ];

  epdfinfo = pkgs.runCommand "epdfinfo-link" { } ''
    mkdir -p $out/bin
    ln -s ${pkgs-unstable.emacsPackages.pdf-tools}/share/emacs/site-lisp/elpa/pdf-tools-*/epdfinfo $out/bin/epdfinfo
  '';

in
{
  home.packages = [
    emacsPackage
    epdfinfo
  ];

  home.file = lib.genAttrs [
    ".emacs.d/init.el"
    ".emacs.d/early-init.el"
    ".emacs.d/lisp"
    ".emacs.d/org"
    ".emacs.d/snippets"
    ".emacs.d/dashboard"
    ".emacs.d/quotes.txt"
    ".emacs.d/snoopy.png"
  ] (p: { source = link ("home/emacs/" + lib.removePrefix ".emacs.d/" p); })
;

  systemd.user.services.emacs = {
    Unit = {
      Description = "Emacs daemon";
      PartOf = [ "graphical-session.target" ];
      After = [ "graphical-session.target" ];
      X-RestartIfChanged = false;
    };
    Service = {
      Type = "notify";
      ExecCondition = "/bin/sh -c '! systemctl --user -q is-active ewm.service'";
      NotifyAccess = "all";
      ExecStart = "${emacsPackage}/bin/emacs --fg-daemon";
      ExecStop = "${emacsPackage}/bin/emacsclient --eval '(kill-emacs)'";
      Restart = "on-failure";
      RestartSec = 3;
      Environment = [
        "PATH=/run/current-system/sw/bin:/etc/profiles/per-user/${config.home.username}/bin:%h/.local/bin"
        "SHELL=/run/current-system/sw/bin/fish"
        "COLORTERM=truecolor"
      ];
    };
    Install.WantedBy = [ "graphical-session.target" ];
  };
}
