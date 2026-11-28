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

  emacsPackage = (pkgs-unstable.emacsPackagesFor pkgs-unstable.emacs-pgtk).emacsWithPackages (
    epkgs:
    let
      claude-code-ide = epkgs.melpaBuild {
        pname = "claude-code-ide";
        version = "0.0.1";
        src = inputs.claude-code-ide-el;
        packageRequires = with epkgs; [
          websocket
          web-server
          transient
        ];
        ignoreCompilationError = true;
      };
      scan-mode = epkgs.melpaBuild {
        pname = "scan-mode";
        version = "0.0.1";
        src = inputs.scan-mode;
        ignoreCompilationError = true;
      };
    in
    [ epkgs.treesit-grammars.with-all-grammars ]
    ++ map (name: epkgs.${name}) (lib.filter (name: name != "") (lib.splitString "\n" (builtins.readFile ./emacs/packages.txt)))
    ++ [
      claude-code-ide
      scan-mode
    ]
  );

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
    };
    Service = {
      Type = "notify";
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
