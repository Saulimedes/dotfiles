# Emacs entirely from Nix: no straight.el/package.el at runtime.
# The Lisp config stays editable in place (out-of-store symlinks into this repo).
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
      # not in nixpkgs: pinned through flake inputs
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
    (with epkgs; [
      treesit-grammars.with-all-grammars
      agent-shell aggressive-indent ansible ansible-doc apache-mode auctex
      benchmark-init blamer breadcrumb browse-at-remote calibredb cape consult
      consult-dir consult-eglot corfu csv-mode diff-hl docker dockerfile-mode
      dumb-jump ebuild-mode editorconfig eglot elf-mode elfeed elfeed-protocol
      elfeed-protocol-freshrss embark embark-consult emmet-mode emojify envrc
      esh-autosuggest eshell-syntax-highlighting eshell-up esup
      exec-path-from-shell f flymake-shellcheck fontaine format-all gcmh
      git-messenger git-timemachine gptel gptel-commit graphql-mode hcl-mode
      helpful highlight-indent-guides hl-todo iedit imenu-list jinja2-mode
      json-mode k8s-mode kubel kubernetes logview magit majutsu marginalia
      markdown-mode meow modus-themes move-text multi-vterm multiple-cursors
      nerd-icons-corfu nginx-mode nov orderless org-modern org-pomodoro
      org-roam org-super-agenda ox-epub page-break-lines pass pcap-mode
      pdf-tools pinentry projectile pulsar rainbow-delimiters rainbow-mode
      restart-emacs restclient scss-mode shell-pop solaire-mode
      spacious-padding sql-indent ssh-config-mode super-save symbol-overlay
      systemd tldr toml-mode typescript-mode vertico visual-fill-column vterm
      vundo wallabag web-mode wgrep which-key winum x509-mode yaml-mode
      yasnippet yasnippet-snippets zig-mode clipmon dirvish dired-open
    ])
    ++ [
      claude-code-ide
      scan-mode
    ]
  );

  # init.code-tools.el uses (executable-find "epdfinfo")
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

  # early-init.el sets user-emacs-directory to ~/.cache/emacs, so ~/.emacs.d
  # only holds the (read-mostly) config; symlink entries, not the directory.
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
