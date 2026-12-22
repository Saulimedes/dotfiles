{ pkgs, lib }:
let
  schemes = "${pkgs.base16-schemes}/share/themes";

  readScheme =
    file:
    let
      lines = lib.splitString "\n" (builtins.readFile "${schemes}/${file}.yaml");
      m = map (l: builtins.match "^ +(base0[0-9A-F]): \"#?([0-9A-Fa-f]{6})\".*" l) lines;
    in
    builtins.listToAttrs (
      map (x: lib.nameValuePair (builtins.elemAt x 0) (lib.toLower (builtins.elemAt x 1))) (
        builtins.filter (x: x != null) m
      )
    );

  papirus = pkgs.papirus-icon-theme;

  papirusColored =
    color:
    let
      base = pkgs.papirus-icon-theme.override { inherit color; };
    in
    pkgs.runCommand "papirus-icon-theme-${color}"
      {
        nativeBuildInputs = [ pkgs.gtk3 ];
        propagatedBuildInputs = [
          pkgs.kdePackages.breeze-icons
          pkgs.hicolor-icon-theme
        ];
      }
      ''
        mkdir -p $out/share/icons
        for v in Dark Light; do
          dst=$out/share/icons/Papirus-$v-${color}
          cp -a --no-preserve=mode ${base}/share/icons/Papirus-$v $dst
          rm -f $dst/icon-theme.cache
          find $dst -type l | while read -r l; do
            t=$(readlink "$l")
            case $t in
              ../Papirus/* | ../../Papirus/*) ln -sfn "${base}/share/icons/Papirus/''${t#*Papirus/}" "$l" ;;
            esac
          done
          sed -i "s/^Name=Papirus-$v\$/Name=Papirus-$v-${color}/" $dst/index.theme
          gtk-update-icon-cache --force $dst
        done
      '';

  adw =
    dark: other: color: extra:
    {
      inherit dark other;
      gtk = {
        package = pkgs.adw-gtk3;
        name = if dark then "adw-gtk3-dark" else "adw-gtk3";
        generated = true;
      };
      icons = {
        package = papirusColored color;
        name = "Papirus-${if dark then "Dark" else "Light"}-${color}";
      };
    }
    // extra;

  themes = {
    hackers-green = adw true "silver" "green" { palette = palettes.hackers-green; };
    black-pearl = adw true "silver" "bluegrey" { palette = palettes.black-pearl; };
    ocean-dark = adw true "silver" "bluegrey" { palette = palettes.ocean-dark; };
    synthwave84 = adw true "silver" "magenta" { palette = palettes.synthwave84; };
    cyberpunk = adw true "silver" "yellow" { palette = palettes.cyberpunk; };
    dusklight = adw true "silver" "orange" { palette = palettes.dusklight; };
    flexoki-dark = adw true "flexoki-light" "teal" { scheme = "flexoki-dark"; accent = "3aa99f"; };
    flexoki-light = adw false "flexoki-dark" "teal" { scheme = "flexoki-light"; };
    gruvbox-material = adw true "gruvbox-light" "paleorange" { scheme = "gruvbox-material-dark-medium"; accent = "89b482"; };
    kanagawa = adw true "silver" "yaru" { scheme = "kanagawa"; accent = "c8c093"; };
    one-dark = adw true "silver" "blue" { scheme = "onedark"; accent = "4497d1"; };
    starfield = adw false "black" "bluegrey" { palette = palettes.starfield; };
    "0x96f" = adw true "silver" "cyan" { scheme = "0x96f"; };
    ayu-dark = adw true "silver" "orange" { scheme = "ayu-dark"; accent = "ffb454"; };
    catppuccin-latte = adw false "catppuccin-mocha" "violet" { scheme = "catppuccin-latte"; accent = "8839ef"; };
    catppuccin-frappe = adw true "catppuccin-latte" "violet" { scheme = "catppuccin-frappe"; accent = "ca9ee6"; };
    catppuccin-macchiato = adw true "catppuccin-latte" "violet" { scheme = "catppuccin-macchiato"; accent = "c6a0f6"; };
    catppuccin-mocha = adw true "catppuccin-latte" "violet" { scheme = "catppuccin-mocha"; accent = "cba6f7"; };
    rose-pine = adw true "rose-pine-dawn" "pink" { scheme = "rose-pine"; };
    rose-pine-dawn = adw false "rose-pine" "pink" { scheme = "rose-pine-dawn"; };
    poimandres = adw true "silver" "teal" { palette = palettes.poimandres; };
    sugarplum = adw true "silver" "violet" { palette = palettes.sugarplum; };
    nord-light = {
      scheme = "nord-light";
      dark = false;
      other = "nord";
      gtk = {
        package = pkgs.adw-gtk3;
        name = "adw-gtk3";
        generated = true;
      };
      icons = {
        package = papirusColored "nordic";
        name = "Papirus-Light-nordic";
      };
    };
    alucard = {
      palette = palettes.alucard;
      dark = false;
      other = "dracula";
      gtk = {
        package = pkgs.adw-gtk3;
        name = "adw-gtk3";
        generated = true;
      };
      icons = {
        package = papirusColored "violet";
        name = "Papirus-Light-violet";
      };
    };
    yorha = {
      palette = palettes.yorha;
      dark = false;
      other = "black";
      gtk = {
        package = pkgs.adw-gtk3;
        name = "adw-gtk3";
        generated = true;
      };
      icons = {
        package = papirusColored "brown";
        name = "Papirus-Light-brown";
      };
    };
    tokyo-night = {
      scheme = "tokyo-night-terminal-dark";
      dark = true;
      other = "tokyo-night-light";
      gtk = {
        package = pkgs.tokyonight-gtk-theme;
        name = "Tokyonight-Dark";
      };
      icons = {
        package = papirus;
        name = "Papirus-Dark";
      };
    };
    tokyo-night-light = {
      scheme = "tokyo-night-terminal-light";
      dark = false;
      other = "tokyo-night";
      gtk = {
        package = pkgs.tokyonight-gtk-theme;
        name = "Tokyonight-Light";
      };
      icons = {
        package = papirus;
        name = "Papirus-Light";
      };
    };
    nord = {
      scheme = "nord";
      dark = true;
      other = "nord-light";
      gtk = {
        package = pkgs.nordic;
        name = "Nordic";
      };
      icons = {
        package = papirusColored "nordic";
        name = "Papirus-Dark-nordic";
      };
    };
    gruvbox = {
      scheme = "gruvbox-dark-medium";
      dark = true;
      other = "gruvbox-light";
      gtk = {
        package = pkgs.gruvbox-gtk-theme;
        name = "Gruvbox-Dark";
      };
      icons = {
        package = papirusColored "orange";
        name = "Papirus-Dark-orange";
      };
    };
    black = {
      palette = palettes.black;
      dark = true;
      other = "silver";
      gtk = {
        package = pkgs.adw-gtk3;
        name = "adw-gtk3-dark";
        generated = true;
      };
      icons = {
        package = papirus;
        name = "Papirus-Dark";
      };
    };
    silver = {
      palette = palettes.silver;
      dark = false;
      other = "black";
      gtk = {
        package = pkgs.adw-gtk3;
        name = "adw-gtk3";
        generated = true;
      };
      icons = {
        package = papirus;
        name = "Papirus-Light";
      };
    };
    dracula = {
      scheme = "dracula";
      accent = "bd93f9";
      dark = true;
      other = "alucard";
      gtk = {
        package = pkgs.adw-gtk3;
        name = "adw-gtk3-dark";
        generated = true;
      };
      icons = {
        package = papirusColored "violet";
        name = "Papirus-Dark-violet";
      };
    };
    seti = {
      palette = palettes.seti;
      dark = true;
      other = "tokyo-night-light";
      gtk = {
        package = pkgs.adw-gtk3;
        name = "adw-gtk3-dark";
        generated = true;
      };
      icons = {
        package = papirusColored "green";
        name = "Papirus-Dark-green";
      };
    };
    tron = {
      palette = palettes.tron;
      dark = true;
      other = "tokyo-night-light";
      gtk = {
        package = pkgs.adw-gtk3;
        name = "adw-gtk3-dark";
        generated = true;
      };
      icons = {
        package = papirusColored "cyan";
        name = "Papirus-Dark-cyan";
      };
    };
    gruvbox-light = {
      scheme = "gruvbox-light-medium";
      dark = false;
      other = "gruvbox";
      gtk = {
        package = pkgs.gruvbox-gtk-theme;
        name = "Gruvbox-Light";
      };
      icons = {
        package = papirusColored "orange";
        name = "Papirus-Light-orange";
      };
    };
  };

  default = "tokyo-night";

  palettes = {
    hackers-green = {
      base00 = "000000"; base01 = "0a0a0a"; base02 = "1a1a1a"; base03 = "6e6e6e";
      base04 = "8a8a8a"; base05 = "a0a0a0"; base06 = "c8c8c8"; base07 = "ffffff";
      base08 = "ffb5b5"; base09 = "ffc58a"; base0A = "fff19e"; base0B = "11ff00";
      base0C = "7dffd0"; base0D = "5fd75f"; base0E = "acf7d2"; base0F = "3fa356";
      accent = "11ff00";
    };
    black-pearl = {
      base00 = "080c12"; base01 = "151920"; base02 = "1e2329"; base03 = "7d848c";
      base04 = "a5aaaf"; base05 = "cfd1d1"; base06 = "e2e3e4"; base07 = "ffffff";
      base08 = "ffb5b5"; base09 = "ffc9a0"; base0A = "fff19e"; base0B = "acf7d2";
      base0C = "a6dde3"; base0D = "a9c7ea"; base0E = "d7bdf0"; base0F = "c7b299";
      accent = "e2e3e4";
    };
    ocean-dark = {
      base00 = "0c1016"; base01 = "171b22"; base02 = "252a31"; base03 = "78879a";
      base04 = "a3b0c0"; base05 = "d0d8e3"; base06 = "e3e9f0"; base07 = "ffffff";
      base08 = "ffb5b5"; base09 = "ffc49a"; base0A = "fff19e"; base0B = "acf7d2";
      base0C = "7db1c3"; base0D = "8fb4e0"; base0E = "c3b1e1"; base0F = "4a7891";
      accent = "7db1c3";
    };
    synthwave84 = {
      base00 = "171529"; base01 = "262439"; base02 = "34294f"; base03 = "848bbd";
      base04 = "bbb4dc"; base05 = "ffd7ea"; base06 = "ffeaf4"; base07 = "ffffff";
      base08 = "fe4450"; base09 = "ff8b39"; base0A = "fede5d"; base0B = "72f1b8";
      base0C = "36f9f6"; base0D = "6aa8ff"; base0E = "ff7ed8"; base0F = "b084eb";
      accent = "ff7ed8";
    };
    cyberpunk = {
      base00 = "000000"; base01 = "121212"; base02 = "262626"; base03 = "8a8a8a";
      base04 = "d98286"; base05 = "ff676c"; base06 = "ff9a9d"; base07 = "ffffff";
      base08 = "ed1c4a"; base09 = "ff8a1e"; base0A = "fcee0b"; base0B = "5cf29a";
      base0C = "03d8f3"; base0D = "4aa8ff"; base0E = "d65cff"; base0F = "b8860b";
      accent = "03d8f3";
    };
    dusklight = {
      base00 = "070921"; base01 = "04142e"; base02 = "1e223d"; base03 = "5f8bb0";
      base04 = "7fb4dd"; base05 = "99dfff"; base06 = "c4ecff"; base07 = "ffffff";
      base08 = "ff6b6b"; base09 = "ff8000"; base0A = "ffd166"; base0B = "8ce99a";
      base0C = "5ee7e0"; base0D = "5aa9ff"; base0E = "c59bff"; base0F = "b5651d";
      accent = "ff8000";
    };
    starfield = {
      base00 = "e6e7e8"; base01 = "dadcde"; base02 = "c8cbd0"; base03 = "565c66";
      base04 = "4d535c"; base05 = "23272e"; base06 = "171a1f"; base07 = "0d0f12";
      base08 = "b3202f"; base09 = "a8440f"; base0A = "7d5c12"; base0B = "3f6b3a";
      base0C = "1f6475"; base0D = "2b4d7d"; base0E = "6d4276"; base0F = "7a4a2e";
      accent = "2b4d7d";
    };
    poimandres = {
      base00 = "1a1e28"; base01 = "252b37"; base02 = "303340"; base03 = "767c9d";
      base04 = "a6accd"; base05 = "a6accd"; base06 = "e4f0fb"; base07 = "ffffff";
      base08 = "d0679d"; base09 = "f087bd"; base0A = "fffac2"; base0B = "5de4c7";
      base0C = "add7ff"; base0D = "89ddff"; base0E = "fcc5e9"; base0F = "91b4d5";
      accent = "5de4c7";
    };
    sugarplum = {
      base00 = "111147"; base01 = "1b1b5a"; base02 = "2c2c6e"; base03 = "6a6aa8";
      base04 = "a175d4"; base05 = "db7ddd"; base06 = "f9f3f9"; base07 = "ffffff";
      base08 = "5ca8dc"; base09 = "01f5c7"; base0A = "249a84"; base0B = "53b397";
      base0C = "f9f3f9"; base0D = "db7ddd"; base0E = "d0beee"; base0F = "b577fd";
      accent = "b577fd";
    };
    alucard = {
      base00 = "fffbeb"; base01 = "e2deca"; base02 = "cfcfde"; base03 = "6c664b";
      base04 = "6c664b"; base05 = "1f1f1f"; base06 = "2c2b31"; base07 = "2c2b31";
      base08 = "cb3a2a"; base09 = "a34d14"; base0A = "846e15"; base0B = "14710a";
      base0C = "036a96"; base0D = "644ac9"; base0E = "a3144d"; base0F = "644ac9";
    };
    yorha = {
      base00 = "d1cdb7"; base01 = "dcd8c0"; base02 = "bab5a1"; base03 = "77725f";
      base04 = "625d50"; base05 = "454138"; base06 = "38342d"; base07 = "2b2822";
      base08 = "9c3d2c"; base09 = "9a5222"; base0A = "755a10"; base0B = "4d5d2a";
      base0C = "35615c"; base0D = "3b546f"; base0E = "704862"; base0F = "6e523b";
      accent = "57534a";
    };
    black = {
      base00 = "000000"; base01 = "0a0a0a"; base02 = "1c1c1c"; base03 = "6e6e6e";
      base04 = "9a9a9a"; base05 = "f2f2f2"; base06 = "ffffff"; base07 = "ffffff";
      base08 = "ff5f5f"; base09 = "ffa05f"; base0A = "ffd75f"; base0B = "7ee787";
      base0C = "5fd7d7"; base0D = "8ab4ff"; base0E = "c792ea"; base0F = "b08968";
      seg = "1c1c1c";
    };
    silver = {
      base00 = "e6e6e6"; base01 = "d8d8d8"; base02 = "c8c8c8"; base03 = "7a7a7a";
      base04 = "5a5a5a"; base05 = "1c1c1c"; base06 = "111111"; base07 = "000000";
      base08 = "c62828"; base09 = "e65100"; base0A = "9a7b00"; base0B = "2e7d32";
      base0C = "00838f"; base0D = "1f5fbf"; base0E = "7b3fb5"; base0F = "8d6e63";
      seg = "c8c8c8";
    };
    seti = {
      base00 = "151718"; base01 = "1e2326"; base02 = "434546"; base03 = "41535b";
      base04 = "858d8a"; base05 = "d4d7d6"; base06 = "eeeeee"; base07 = "ffffff";
      base08 = "ce4045"; base09 = "db7b55"; base0A = "dccd69"; base0B = "9fca56";
      base0C = "55dbbe"; base0D = "55b5db"; base0E = "a074c4"; base0F = "8a553f";
      bar = "0d1011";
    };
    tron = {
      base00 = "000000"; base01 = "020c14"; base02 = "06283d"; base03 = "2a6f8f";
      base04 = "4aa3c7"; base05 = "7fdbff"; base06 = "b5ecff"; base07 = "e6faff";
      base08 = "ff3d3d"; base09 = "ff8a00"; base0A = "ffd24a"; base0B = "2bf5b0";
      base0C = "00e5ff"; base0D = "00c8ff"; base0E = "7a6bff"; base0F = "0a7fa8";
      seg = "06283d";
    };
  };

  futureCursors =
    lib.genAttrs [ "ayu-dark" "cyberpunk" "dusklight" "synthwave84" ] (_: "Future-cursors")
    // lib.genAttrs [ "black" "silver" "starfield" ] (_: "Future-dark-cursors");

  mkTheme =
    name: t:
    let
      p = if t ? palette then t.palette else readScheme t.scheme;
      c = k: "#${p.${k}}";
      bg = c "base00";
      bgAlt = c "base01";
      sel = c "base02";
      luminance =
        k:
        let
          channel = i: lib.fromHexString (builtins.substring i 2 p.${k});
          square = i: channel i * channel i;
        in
        (2126 * square 0 + 7152 * square 2 + 722 * square 4) / 65025.0 / 10000;
      contrast =
        k:
        let
          a = luminance k;
          b = luminance "base00";
        in
        (lib.max a b + 0.05) / (lib.min a b + 0.05);
      readable = lib.findFirst (k: contrast k >= 3.5) "base05" [ "base03" "base04" ];
      cursor = futureCursors.${name} or (if t.dark then "TheDot-Light" else "TheDot-Dark");
      muted = c (if t.wallpaper or true then readable else "base03");
      fg = c "base05";
      red = c "base08";
      orange = c "base09";
      yellow = c "base0A";
      green = c "base0B";
      cyan = c "base0C";
      blue = c "base0D";
      accent = if p ? accent then c "accent" else if t ? accent then "#${t.accent}" else blue;
      bar = if p ? bar then c "bar" else bg;
      seg = if p ? seg then c "seg" else bgAlt;
      dim = c "base04";
      generated = !(t.wallpaper or true);
      lum = h:
        let
          square = i: let v = lib.fromHexString (builtins.substring i 2 h); in v * v;
        in
        (2126 * square 0 + 7152 * square 2 + 722 * square 4) / 65025.0 / 10000;
      ratio = a: b: (lib.max (lum a) (lum b) + 0.05) / (lib.min (lum a) (lum b) + 0.05);
      mix = a: b: w: lib.concatMapStrings (i:
        let v = k: lib.fromHexString (builtins.substring i 2 k); in
        lib.fixedWidthString 2 "0" (lib.toLower (lib.toHexString ((v a * w + v b * (100 - w)) / 100)))
      ) [ 0 2 4 ];
      onRegion = s: if ratio p.base07 s > ratio p.base05 s then p.base07 else p.base05;
      candidates = lib.concatMap (src: map (mix src p.base00) [ 14 18 22 26 30 34 38 44 50 ]) [
        (lib.removePrefix "#" accent) p.base05
      ];
      visible = bgMin: fgMin: s: ratio s p.base00 >= bgMin && ratio (onRegion s) s >= fgMin;
      regionHex = lib.findFirst (visible 1.5 4.5) (lib.findFirst (visible 1.35 3.8) p.base02 candidates) candidates;
      region = if generated then sel else "#${regionHex}";
      regionFg = if generated then fg else "#${onRegion regionHex}";
      magenta = c "base0E";
      noHash = s: lib.removePrefix "#" s;
      rgba = s: a: "rgba(${noHash s}${a})";
      onAccent = if ratio "000000" (noHash accent) > ratio "ffffff" (noHash accent) then "000000" else "ffffff";
      accentHover = mix (noHash accent) (if onAccent == "000000" then "ffffff" else "000000") 75;
      ansi = [
        (c "base00") red green yellow blue magenta cyan fg
        muted red green yellow blue magenta cyan (c "base07")
      ];
      gtkSettings = ''
        [Settings]
        gtk-theme-name=${t.gtk.name}
        gtk-icon-theme-name=${t.icons.name}
        gtk-cursor-theme-name=${cursor}
        gtk-cursor-theme-size=24
        gtk-application-prefer-dark-theme=${if t.dark then "1" else "0"}
      '';
      gtkColors = ''
        @define-color accent_bg_color ${accent};
        @define-color accent_fg_color ${bg};
        @define-color accent_color ${accent};
        @define-color destructive_bg_color ${red};
        @define-color destructive_fg_color ${bg};
        @define-color destructive_color ${red};
        @define-color success_bg_color ${green};
        @define-color success_fg_color ${bg};
        @define-color success_color ${green};
        @define-color warning_bg_color ${yellow};
        @define-color warning_fg_color ${bg};
        @define-color warning_color ${yellow};
        @define-color error_bg_color ${red};
        @define-color error_fg_color ${bg};
        @define-color error_color ${red};
        @define-color window_bg_color ${bg};
        @define-color window_fg_color ${fg};
        @define-color view_bg_color ${bg};
        @define-color view_fg_color ${fg};
        @define-color headerbar_bg_color ${bgAlt};
        @define-color headerbar_fg_color ${fg};
        @define-color headerbar_border_color ${sel};
        @define-color headerbar_backdrop_color ${bg};
        @define-color headerbar_shade_color ${sel};
        @define-color card_bg_color ${bgAlt};
        @define-color card_fg_color ${fg};
        @define-color card_shade_color ${sel};
        @define-color dialog_bg_color ${bgAlt};
        @define-color dialog_fg_color ${fg};
        @define-color popover_bg_color ${bgAlt};
        @define-color popover_fg_color ${fg};
        @define-color popover_shade_color ${sel};
        @define-color sidebar_bg_color ${bgAlt};
        @define-color sidebar_fg_color ${fg};
        @define-color sidebar_backdrop_color ${bg};
        @define-color sidebar_shade_color ${sel};
        @define-color secondary_sidebar_bg_color ${bg};
        @define-color secondary_sidebar_fg_color ${fg};
        @define-color secondary_sidebar_backdrop_color ${bg};
        @define-color secondary_sidebar_shade_color ${sel};
        @define-color thumbnail_bg_color ${bgAlt};
        @define-color thumbnail_fg_color ${fg};
        @define-color shade_color ${if t.dark then "rgba(0,0,0,0.5)" else "rgba(0,0,0,0.12)"};
        @define-color scrollbar_outline_color ${sel};

        /* thin accent hairlines instead of grey chrome; selection in the accent */
        window, .background { color: ${fg}; }
        selection, *:selected { background-color: ${accent}; color: ${bg}; }
        entry, button { border-color: ${muted}; }
        separator { background-color: ${sel}; }
        scale highlight, progressbar progress, levelbar block.filled { background-color: ${accent}; background-image: none; color: ${bg}; }
        scale slider { background-color: ${fg}; background-image: none; border-color: ${accent}; }
        scale trough, progressbar trough, levelbar trough { background-color: ${sel}; }
        switch { background-color: ${sel}; border-color: ${muted}; }
        switch:checked { background-color: ${accent}; }
        switch slider { background-color: ${fg}; background-image: none; }
        check:checked, radio:checked { background-color: ${accent}; background-image: none; color: ${bg}; border-color: ${accent}; }
        notebook > header > tabs > tab:checked, tabs tab:checked { box-shadow: inset 0 -2px ${accent}; }
        link, *:link { color: ${accent}; }
      '';
      tmuxConf = ''
        set -g status-style "bg=${bar},fg=${fg}"
        set -g message-style "bg=${seg},fg=${fg}"
        set -g message-command-style "bg=${seg},fg=${fg}"
        set -g mode-style "bg=${green},fg=${bg}"
        set -g status-left '#[bg=${green},fg=${bg},bold] #S #[bg=${seg},fg=${blue},nobold] #H #[bg=${bar}]'
        set-window-option -g window-status-format "#[fg=${cyan},bg=${seg}] #I #[fg=${dim}]#W#[fg=${magenta}]#F #[bg=${bar}]"
        set-window-option -g window-status-current-format "#[fg=${bg},bg=${green},bold] #I #[fg=${fg},bg=${seg},nobold] #W#[fg=${yellow}]#F #[bg=${bar}]"
        set -g status-right ""
        set -g window-status-separator ""
        set -g pane-active-border-style "fg=${green}"
        set -g pane-border-style "fg=${muted}"
      '';
      paletteJson = builtins.toJSON {
        version = 2;
        dark = {
          primary = accent;
          on_primary = bg;
          secondary = magenta;
          on_secondary = bg;
          tertiary = cyan;
          on_tertiary = bg;
          error = red;
          on_error = bg;
          surface = bg;
          on_surface = fg;
          on_surface_variant = dim;
          surface_container = bgAlt;
          outline_variant = sel;
          shadow = "#000000";
          hover = sel;
          on_hover = fg;
          terminal = {
            background = bg;
            foreground = fg;
            cursor = fg;
            cursor_text = bg;
            selection_bg = fg;
            selection_fg = bg;
            normal = { black = bg; inherit red green yellow blue magenta cyan; white = fg; };
            bright = { black = muted; inherit red green yellow blue magenta cyan; white = c "base07"; };
          };
        };
      };
      emacsColors = lib.concatStringsSep " " (
        map (k: ":${k} \"${c k}\"") (builtins.filter (k: k != "accent" && k != "bar" && k != "seg") (builtins.attrNames p))
        ++ [ ":accent \"${accent}\"" ]
        ++ lib.optionals (!generated) [ ":region \"${region}\"" ":region-fg \"${regionFg}\"" ]
      );
      tint = col: w: "#${mix (lib.removePrefix "#" col) p.base00 w}";
      claudeJson = builtins.toJSON {
        name = "Nix";
        base = if t.dark then "dark" else "light";
        overrides = {
          claude = accent;
          text = regionFg;
          inverseText = bg;
          inactive = muted;
          subtle = tint fg 35;
          suggestion = blue;
          permission = blue;
          remember = magenta;
          success = green;
          error = red;
          warning = yellow;
          merged = magenta;
          promptBorder = muted;
          planMode = cyan;
          autoAccept = magenta;
          bashBorder = magenta;
          ide = blue;
          fastMode = orange;
          diffAdded = tint green 20;
          diffAddedDimmed = tint green 12;
          diffAddedWord = tint green 34;
          diffRemoved = tint red 20;
          diffRemovedDimmed = tint red 12;
          diffRemovedWord = tint red 34;
          userMessageBackground = tint fg 8;
          userMessageBackgroundHover = tint fg 12;
          bashMessageBackgroundColor = tint fg 8;
          memoryBackgroundColor = tint fg 8;
          messageActionsBackground = region;
          selectionBg = region;
          briefLabelYou = accent;
          briefLabelClaude = blue;
        };
      };
      btop = lib.concatStringsSep "\n" (
        lib.mapAttrsToList (k: v: "theme[${k}]=\"${v}\"") {
          main_bg = "";
          main_fg = fg;
          title = fg;
          hi_fg = blue;
          selected_bg = region;
          selected_fg = regionFg;
          inactive_fg = muted;
          graph_text = fg;
          meter_bg = sel;
          proc_misc = blue;
          cpu_box = muted;
          mem_box = muted;
          net_box = muted;
          proc_box = muted;
          div_line = muted;
          temp_start = green;
          temp_mid = yellow;
          temp_end = red;
          cpu_start = green;
          cpu_mid = yellow;
          cpu_end = red;
          free_start = green;
          free_mid = green;
          free_end = green;
          cached_start = blue;
          cached_mid = blue;
          cached_end = blue;
          available_start = cyan;
          available_mid = cyan;
          available_end = cyan;
          used_start = yellow;
          used_mid = orange;
          used_end = red;
          download_start = magenta;
          download_mid = blue;
          download_end = cyan;
          upload_start = magenta;
          upload_mid = blue;
          upload_end = cyan;
        }
      );
    in
    pkgs.runCommand "theme-${name}" { nativeBuildInputs = [ pkgs.imagemagick ]; } ''
      mkdir -p $out
      echo -n ${name} > $out/name
      echo -n ${cursor} > $out/cursor
      echo -n ${t.gtk.name} > $out/gtk-theme
      echo -n ${t.icons.name} > $out/icon-theme
      echo -n ${if t.dark then "prefer-dark" else "default"} > $out/color-scheme
      echo -n ${t.other} > $out/other

      cat > $out/palette.json <<'EOF'
      ${paletteJson}
      EOF

      cat > $out/gtk-settings.ini <<'EOF'
      ${gtkSettings}
      EOF
      ${
        if t.gtk.generated or false then
          ''
            cat > $out/gtk-colors.css <<'EOF'
            ${gtkColors}
            EOF
            mkdir -p $out/gtk-4.0
            cp $out/gtk-colors.css $out/gtk-4.0/gtk.css
          ''
        else
          ''
            gtkdir=${t.gtk.package}/share/themes/${t.gtk.name}
            ln -s $gtkdir/gtk-4.0 $out/gtk-4.0 || true
          ''
      }

      cat > $out/tmux.conf <<'EOF'
      ${tmuxConf}
      EOF


      cat > $out/swaylock.conf <<'EOF'
      color=000000
      indicator-idle-visible
      indicator-radius=90
      indicator-thickness=10
      inside-color=${noHash (if t.dark then fg else bg)}
      inside-clear-color=${noHash (if t.dark then fg else bg)}
      inside-ver-color=${noHash (if t.dark then fg else bg)}
      inside-wrong-color=${noHash (if t.dark then fg else bg)}
      ring-color=${noHash accent}
      ring-clear-color=${noHash muted}
      ring-ver-color=${noHash green}
      ring-wrong-color=${noHash red}
      key-hl-color=${noHash magenta}
      bs-hl-color=${noHash red}
      line-uses-inside
      separator-color=00000000
      text-color=00000000
      text-caps-lock-color=00000000
      text-clear-color=00000000
      text-ver-color=00000000
      text-wrong-color=00000000
      EOF

      cat > $out/greeter.toml <<'EOF'

      [appearance]
      scheme = "Synced"
      theme_mode = "${if t.dark then "dark" else "light"}"
      hide_logo = true
      scheme_selector_position = "hidden"
      corner_radius_scale = 0.0
      font_family = "Noto Sans"

      [appearance.palette]
      primary = "${accent}"
      on_primary = "${bg}"
      secondary = "${magenta}"
      on_secondary = "${bg}"
      tertiary = "${cyan}"
      on_tertiary = "${bg}"
      error = "${red}"
      on_error = "${bg}"
      surface = "${bg}"
      on_surface = "${fg}"
      surface_variant = "${bgAlt}"
      on_surface_variant = "${dim}"
      outline = "${muted}"
      shadow = "#000000"
      hover = "${sel}"
      on_hover = "${fg}"

      [appearance.wallpaper]
      path = "color:${bg}"
      EOF

      magick ${../home/config/fastfetch/logo.png} -fill '${accent}' -colorize 100 $out/logo.png

      cat > $out/firefox.css <<'EOF'
      :root {
        --toolbox-background-color: ${bg} !important;
        --toolbox-background-color-inactive: ${bg} !important;
        --toolbox-text-color: ${fg} !important;
        --toolbar-background-color: ${bg} !important;
        --toolbar-text-color: ${fg} !important;
        --toolbar-field-background-color: ${bgAlt} !important;
        --toolbar-field-background-color-focus: ${bgAlt} !important;
        --toolbar-field-text-color: ${fg} !important;
        --toolbar-field-text-color-focus: ${fg} !important;
        --toolbarbutton-icon-fill: ${fg} !important;
        --tab-background-color-selected: ${sel} !important;
        --tab-text-color-selected: ${fg} !important;
        --panel-background-color: ${bg} !important;
        --panel-text-color: ${fg} !important;
        --focus-outline-color: ${accent} !important;
        --tab-border-radius: 0px !important;
        --toolbarbutton-border-radius: 0px !important;
      }
      #navigator-toolbox, #TabsToolbar, #nav-bar, #PersonalToolbar, #sidebar-box, #sidebar-main, sidebar-main, #browser {
        background-color: ${bg} !important;
        color: ${fg} !important;
      }
      #tabbrowser-tabbox, #tabbrowser-tabpanels, .browserContainer {
        background-color: ${bg} !important;
      }
      .tab-background { border-radius: 0 !important; }
      .tab-background[selected] {
        background: ${sel} !important;
        outline: 1px solid ${accent} !important;
      }
      .urlbar-background, #urlbar-background {
        background-color: ${bgAlt} !important;
        border-radius: 0 !important;
      }
      EOF

      cat > $out/firefox-content.css <<'EOF'
      @-moz-document url("about:newtab"), url("about:home"), url("about:blank"), url("about:privatebrowsing"), url-prefix("chrome://browser/content/blanktab") {
        html, body { background-color: ${bg} !important; color: ${fg} !important; }
      }
      EOF

      cat > $out/thunderbird.css <<'EOF'
      :root {
        --toolbar-bgcolor: ${bg} !important;
        --toolbar-background-color: ${bg} !important;
        --toolbar-text-color: ${fg} !important;
        --toolbar-field-background-color: ${bgAlt} !important;
        --toolbar-field-text-color: ${fg} !important;
        --toolbarbutton-icon-fill: ${fg} !important;
        --sidebar-background-color: ${bg} !important;
        --sidebar-text-color: ${fg} !important;
        --sidebar-border-color: ${bgAlt} !important;
        --tabs-toolbar-background-color: ${bg} !important;
        --spaces-bg-color: ${bg} !important;
        --tree-view-bg: ${bg} !important;
        --tree-card-background: ${bg} !important;
        --tree-card-background-selected: ${sel} !important;
        --tree-card-background-selected-current: ${sel} !important;
        --treeitem-background-selected: ${sel} !important;
        --treeitem-background-hover: ${bgAlt} !important;
        --treeitem-text-active: ${fg} !important;
        --selected-item-color: ${accent} !important;
        --selected-item-text-color: ${bg} !important;
        --focus-outline-color: ${accent} !important;
      }
      #messengerBody, #navigation-toolbox, #unifiedToolbar, unified-toolbar, #unifiedToolbarContainer,
      #tabs-toolbar, #spacesToolbar, #tabmail, #tabpanelcontainer, #folderPane, #folderTree,
      #threadPane, #threadTree, #messagePane, #messagepanewrapper, #messageHeader, #status-bar,
      #accountCentral, .list-header-bar, tree-view, tree-view-table thead, tree-view-table th {
        background-color: ${bg} !important;
        color: ${fg} !important;
      }
      EOF

      cat > $out/kando.json <<'EOF'
      {"background-color":"${accent}","text-color":"#${onAccent}","border-color":"#${onAccent}","hover-color":"#${accentHover}"}
      EOF

      cat > $out/mako.conf <<'EOF'
      background-color=${bg}
      text-color=${fg}
      border-color=${accent}
      [urgency=critical]
      border-color=${red}
      EOF

      cat > $out/fuzzel.ini <<'EOF'
      [main]
      icon-theme=${t.icons.name}
      [colors]
      background=${lib.removePrefix "#" bg}ff
      text=${lib.removePrefix "#" fg}ff
      input=${lib.removePrefix "#" fg}ff
      prompt=${lib.removePrefix "#" accent}ff
      match=${lib.removePrefix "#" accent}ff
      selection=${lib.removePrefix "#" sel}ff
      selection-text=${lib.removePrefix "#" fg}ff
      selection-match=${lib.removePrefix "#" accent}ff
      border=${lib.removePrefix "#" muted}ff
      EOF

      ${lib.optionalString (t.wallpaper or true) ''
        magick -size 2880x1800 'radial-gradient:${bgAlt}-${bg}' -attenuate 0.08 +noise Gaussian -colorspace sRGB -depth 8 $out/wallpaper.png
      ''}

      cat > $out/labwc.themerc <<'EOF'
      border.width: 2
      window.active.border.color: ${accent}
      window.inactive.border.color: ${muted}
      window.active.title.bg.color: ${bg}
      window.inactive.title.bg.color: ${bg}
      window.active.label.text.color: ${fg}
      window.inactive.label.text.color: ${muted}
      window.active.button.unpressed.image.color: ${fg}
      window.inactive.button.unpressed.image.color: ${muted}
      menu.items.bg.color: ${bg}
      menu.items.text.color: ${fg}
      menu.items.active.bg.color: ${region}
      menu.items.active.text.color: ${regionFg}
      menu.title.bg.color: ${region}
      menu.title.text.color: ${regionFg}
      osd.bg.color: ${bg}
      osd.border.color: ${accent}
      osd.label.text.color: ${fg}
      osd.window-switcher.style-classic.item.active.border.color: ${accent}
      osd.window-switcher.style-classic.item.active.bg.color: ${bg}
      osd.window-switcher.style-thumbnail.item.active.border.color: ${accent}
      osd.window-switcher.style-thumbnail.item.active.bg.color: ${bg}
      osd.window-switcher.preview.border.color: ${accent}
      osd.window-switcher.style-classic.item.active.border.width: 2
      osd.window-switcher.style-thumbnail.item.active.border.width: 2
      EOF

      cat > $out/colors.toml <<'EOF'
      mode = "${if t.dark then "dark" else "light"}"
      background = "${bg}"
      foreground = "${fg}"
      accent = "${accent}"
      selection = "${sel}"
      muted = "${muted}"
      red = "${red}"
      orange = "${orange}"
      yellow = "${yellow}"
      green = "${green}"
      cyan = "${cyan}"
      blue = "${blue}"
      magenta = "${magenta}"
      EOF

      cat > $out/luciole.toml <<'EOF'
      [colors]
      primary = "${accent}"
      on_primary = "${bg}"
      primary_container = "${tint accent 30}"
      on_primary_container = "${fg}"
      secondary = "${magenta}"
      on_secondary = "${bg}"
      secondary_container = "${tint magenta 25}"
      on_secondary_container = "${fg}"
      tertiary = "${cyan}"
      on_tertiary = "${bg}"
      tertiary_container = "${tint cyan 25}"
      on_tertiary_container = "${fg}"
      error = "${red}"
      on_error = "${bg}"
      error_container = "${tint red 25}"
      on_error_container = "${fg}"
      surface = "${bg}"
      on_surface = "${fg}"
      on_surface_variant = "${muted}"
      surface_container_low = "${tint fg 3}"
      surface_container = "${tint fg 6}"
      surface_container_high = "${tint fg 11}"
      surface_container_highest = "${tint fg 16}"
      outline_variant = "${sel}"
      shadow = "#000000"
      scrim = "#000000"
      hover = "${sel}"
      on_hover = "${fg}"
      [dark]
      primary = "${accent}"
      on_primary = "${bg}"
      primary_container = "${tint accent 30}"
      on_primary_container = "${fg}"
      secondary = "${magenta}"
      on_secondary = "${bg}"
      secondary_container = "${tint magenta 25}"
      on_secondary_container = "${fg}"
      tertiary = "${cyan}"
      on_tertiary = "${bg}"
      tertiary_container = "${tint cyan 25}"
      on_tertiary_container = "${fg}"
      error = "${red}"
      on_error = "${bg}"
      error_container = "${tint red 25}"
      on_error_container = "${fg}"
      surface = "${bg}"
      on_surface = "${fg}"
      on_surface_variant = "${muted}"
      surface_container_low = "${tint fg 3}"
      surface_container = "${tint fg 6}"
      surface_container_high = "${tint fg 11}"
      surface_container_highest = "${tint fg 16}"
      outline_variant = "${sel}"
      shadow = "#000000"
      scrim = "#000000"
      hover = "${sel}"
      on_hover = "${fg}"
      [light]
      primary = "${accent}"
      on_primary = "${bg}"
      primary_container = "${tint accent 30}"
      on_primary_container = "${fg}"
      secondary = "${magenta}"
      on_secondary = "${bg}"
      secondary_container = "${tint magenta 25}"
      on_secondary_container = "${fg}"
      tertiary = "${cyan}"
      on_tertiary = "${bg}"
      tertiary_container = "${tint cyan 25}"
      on_tertiary_container = "${fg}"
      error = "${red}"
      on_error = "${bg}"
      error_container = "${tint red 25}"
      on_error_container = "${fg}"
      surface = "${bg}"
      on_surface = "${fg}"
      on_surface_variant = "${muted}"
      surface_container_low = "${tint fg 3}"
      surface_container = "${tint fg 6}"
      surface_container_high = "${tint fg 11}"
      surface_container_highest = "${tint fg 16}"
      outline_variant = "${sel}"
      shadow = "#000000"
      scrim = "#000000"
      hover = "${sel}"
      on_hover = "${fg}"
      EOF

      cat > $out/kitty.conf <<'EOF'
      foreground ${fg}
      background ${bg}
      selection_foreground ${bg}
      selection_background ${fg}
      cursor ${fg}
      cursor_text_color ${bg}
      url_color ${accent}
      active_border_color ${accent}
      inactive_border_color ${muted}
      active_tab_foreground ${bg}
      active_tab_background ${accent}
      inactive_tab_foreground ${fg}
      inactive_tab_background ${sel}
      ${lib.concatStringsSep "\n" (lib.imap0 (i: v: "color${toString i} ${v}") ansi)}
      EOF

      cat > $out/ghostty <<'EOF'
      background = ${bg}
      foreground = ${fg}
      cursor-color = ${fg}
      selection-background = ${region}
      selection-foreground = ${regionFg}
      ${lib.concatStringsSep "\n" (lib.imap0 (i: v: "palette = ${toString i}=${v}") ansi)}
      EOF



      ${lib.optionalString (!generated) "cp ${pkgs.writeText "claude.json" claudeJson} $out/claude.json"}

      cat > $out/btop.theme <<'EOF'
      ${btop}
      EOF

      cat > $out/emacs.el <<'EOF'
      ;; -*- lexical-binding: t; -*-
      ;; generated by theme/default.nix
      (setq my/nix-theme-dark ${if t.dark then "t" else "nil"}
            my/nix-theme-colors '(${emacsColors}))
      EOF
    '';

  built = lib.mapAttrs mkTheme themes;

  collection = pkgs.linkFarm "themes" (lib.mapAttrsToList (n: v: {
    name = n;
    path = v;
  }) built);

  packages = lib.unique (lib.concatMap (t: [ t.gtk.package t.icons.package ]) (lib.attrValues themes));

  script = pkgs.writeShellApplication {
    name = "theme";
    excludeShellChecks = [ "SC2012" "SC2016" ];
    runtimeInputs = with pkgs; [
      coreutils
      findutils
      gnugrep
      procps
      dconf
      libnotify
      mako
      tmux
      gnused
      util-linux
      jq
      systemd
    ];
    text = ''
      themes=${collection}
      state="''${XDG_STATE_HOME:-$HOME/.local/state}/theme"
      cfg="''${XDG_CONFIG_HOME:-$HOME/.config}"

      current() { cat "$state/name" 2>/dev/null || echo ${default}; }

      usage() {
        echo "usage: theme [list|current|set NAME|next|toggle|apply]"
        echo "themes: $(ls "$themes" | tr '\n' ' ')"
      }


      mode_of() { [ "$(cat "$themes/$1/color-scheme")" = prefer-dark ] && echo dark || echo light; }


      apply() {
        local name=$1 dir
        dir=''${2:-$themes/$name}
        [ -d "$dir" ] || { echo "unknown theme: $name" >&2; exit 1; }
        mkdir -p "$state" "$cfg/theme" "$cfg/btop/themes" "$cfg/gtk-3.0" "$cfg/gtk-4.0"
        echo -n "$name" > "$state/name"
        ln -sfn "$dir" "$cfg/theme/current"
        ln -sfn "$cfg/theme/current/btop.theme" "$cfg/btop/themes/current.theme"

        rm -f "$cfg/gtk-3.0/gtk.css"
        [ -e "$dir/gtk-colors.css" ] && cp --no-preserve=mode "$dir/gtk-colors.css" "$cfg/gtk-3.0/gtk.css"
        for v in 3.0 4.0; do
          rm -f "$cfg/gtk-$v/settings.ini"
          cp --no-preserve=mode "$dir/gtk-settings.ini" "$cfg/gtk-$v/settings.ini"
        done
        rm -f "$cfg/gtk-4.0/gtk.css" "$cfg/gtk-4.0/gtk-dark.css"
        rm -rf "$cfg/gtk-4.0/assets"
        if [ -d "$dir/gtk-4.0" ]; then
          for f in gtk.css gtk-dark.css assets; do
            [ -e "$dir/gtk-4.0/$f" ] && ln -sfn "$dir/gtk-4.0/$f" "$cfg/gtk-4.0/$f"
          done
        fi
        dconf write /org/gnome/desktop/interface/gtk-theme "'$(cat "$dir/gtk-theme")'" || true
        dconf write /org/gnome/desktop/interface/icon-theme "'$(cat "$dir/icon-theme")'" || true
        dconf write /org/gnome/desktop/interface/color-scheme "'$(cat "$dir/color-scheme")'" || true
        [ -f "$dir/cursor" ] && dconf write /org/gnome/desktop/interface/cursor-theme "'$(cat "$dir/cursor")'" || true

        pkill -SIGUSR1 kitty 2>/dev/null || true
        pkill -SIGUSR2 -x btop 2>/dev/null || true
        if [ -d "$HOME/.claude" ]; then
          mkdir -p "$HOME/.claude/themes"
          claude=$dir/claude.json
          cp --no-preserve=mode "$claude" "$HOME/.claude/themes/nix.json" 2>/dev/null || true
        fi
        for sock in /tmp/tmux-"$(id -u)"/*; do
          [ -S "$sock" ] && tmux -S "$sock" source-file "$cfg/theme/current/tmux.conf" 2>/dev/null || true
        done
        pkill -SIGUSR2 ghostty 2>/dev/null || true
        kando=$cfg/kando/config.json
        mkdir -p "$cfg/kando"
        [ -s "$kando" ] || echo '{"version":"3.0.1","showIntroductionDialog":false,"enableAchievements":false,"enableAchievementNotifications":false,"enableVersionCheck":false}' > "$kando"
        jq --slurpfile c "$dir/kando.json" '.menuThemeColors.flat = $c[0] | .darkMenuThemeColors.flat = $c[0]' "$kando" > "$kando.new" && mv "$kando.new" "$kando"
        makoctl reload 2>/dev/null || true
        mkdir -p "$cfg/luciole"
        cp --no-preserve=mode "$dir/luciole.toml" "$cfg/luciole/colors.toml"
        cp --no-preserve=mode "$dir/colors.toml" "$cfg/theme/colors.toml"
        mkdir -p "$cfg/labwc"
        cp --no-preserve=mode "$dir/labwc.themerc" "$cfg/labwc/themerc-override"
        pkill -HUP -x labwc 2>/dev/null || true
        systemctl --user try-restart swaybg sfwbar 2>/dev/null || true


        if command -v emacsclient >/dev/null; then
          timeout 5 emacsclient -a false --eval '(when (fboundp (quote my/apply-nix-theme)) (my/apply-nix-theme))' \
            >/dev/null 2>&1 9>&- || true
        fi
      }




      switch() {
        [ -d "$themes/$1" ] || { echo "unknown theme: $1" >&2; exit 1; }
        apply "$1"
        notify-send -t 1500 "theme" "$1" 2>/dev/null || true
      }

      cmd=''${1:-current}
      case $cmd in
        list) ls "$themes"; exit 0 ;;
        current) current; exit 0 ;;
      esac

      mkdir -p "$state"
      exec 9> "$state/lock"
      flock -w 10 9 || { echo "theme: another theme run holds the lock" >&2; exit 1; }

      case $cmd in
        set) switch "''${2:?theme name}" ;;
        apply)
          if [ -d "$themes/$(current)" ]; then
            apply "$(current)"
          else
            switch ${default}
          fi
          ;;
        toggle)
          if [ -d "$themes/$(current)" ]; then
            switch "$(cat "$themes/$(current)/other")"
          else
            switch ${default}
          fi
          ;;
        next)
          mapfile -t all < <(ls "$themes")
          cur=$(current)
          idx=-1
          for i in "''${!all[@]}"; do
            if [ "''${all[$i]}" = "$cur" ]; then idx=$i; fi
          done
          switch "''${all[$(( (idx + 1) % ''${#all[@]} ))]}"
          ;;
        *) usage; exit 2 ;;
      esac
    '';
  };
in
{
  inherit
    themes
    built
    collection
    packages
    script
    default
    ;
}
