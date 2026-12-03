{
  lib,
  pkgs-unstable,
  inputs,
}:
extra:
(pkgs-unstable.emacsPackagesFor pkgs-unstable.emacs-pgtk).emacsWithPackages (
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
  ++ extra
)
