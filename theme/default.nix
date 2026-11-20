# Runtime-switchable themes.
#
# Every theme is generated at build time into one directory in the store
# (colors for the quickshell bar, mako, kitty, ghostty, niri, hyprlock, btop, Emacs, GTK
# settings ...). `theme set <name>` re-points ~/.config/theme/current at it and
# tells every running program to reload, so switching needs no rebuild.
{ pkgs, lib }:
let
  schemes = "${pkgs.base16-schemes}/share/themes";

  # Parse a tinted-theming base16 YAML scheme into { base00 = "1a1b26"; ... }.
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

  # Papirus with its folders recolored (papirus-folders), so the icon theme visibly
  # follows the accent. Papirus-Dark/Light are symlink farms into the base Papirus
  # directory: a variant only re-points those links at the recolored base and
  # renames itself, instead of copying the 200 MB of icons once per theme.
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

  themes = {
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
      other = "tokyo-night-light";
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
    matrix = {
      palette = palettes.matrix;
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
    dracula = {
      scheme = "dracula";
      accent = "bd93f9";
      dark = true;
      other = "tokyo-night-light";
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

  # full base16 palettes for themes without a tinted-theming scheme
  palettes = {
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
    matrix = {
      base00 = "000000"; base01 = "050a05"; base02 = "0b2a12"; base03 = "2d7a3e";
      base04 = "3fa356"; base05 = "00d936"; base06 = "66ff88"; base07 = "b8ffc8";
      base08 = "ff3b3b"; base09 = "ffa028"; base0A = "d4ff3a"; base0B = "00ff41";
      base0C = "00e5a8"; base0D = "39ff14"; base0E = "9dff00"; base0F = "00a82d";
      seg = "0b2a12";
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

  mkTheme =
    name: t:
    let
      p = if t ? palette then t.palette else readScheme t.scheme;
      c = k: "#${p.${k}}";
      # semantic roles (tinted base16 convention)
      bg = c "base00";
      bgAlt = c "base01";
      sel = c "base02";
      muted = c "base03";
      fg = c "base05";
      red = c "base08";
      orange = c "base09";
      yellow = c "base0A";
      green = c "base0B";
      cyan = c "base0C";
      blue = c "base0D";
      accent = if p ? accent then c "accent" else if t ? accent then "#${t.accent}" else blue;
      # tmux status bar: bar background (darker than the window bg in seti) and the
      # segment background; both fall back to theme colors
      bar = if p ? bar then c "bar" else bg;
      seg = if p ? seg then c "seg" else bgAlt;
      dim = c "base04";
      onlineScript = "${pkgs.tmuxPlugins.online-status}/share/tmux-plugins/online-status/scripts/online_status_icon.sh";
      magenta = c "base0E";
      noHash = s: lib.removePrefix "#" s;
      rgba = s: a: "rgba(${noHash s}${a})";
      ansi = [
        (c "base00") red green yellow blue magenta cyan fg
        muted red green yellow blue magenta cyan (c "base07")
      ];
      gtkSettings = ''
        [Settings]
        gtk-theme-name=${t.gtk.name}
        gtk-icon-theme-name=${t.icons.name}
        gtk-cursor-theme-name=Bibata-Modern-Classic
        gtk-cursor-theme-size=20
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
      # Layout from the original Seti tmux theme, with the theme's hues spread over it:
      # session in the accent, host in blue, window index in cyan, flags in
      # magenta/yellow, clock in yellow. The online indicator calls the plugin script
      # directly: the plugin only expands #{online_status} when it loads, so after a
      # live `theme set` (re-sourcing this file) the placeholder stayed empty.
      tmuxConf = ''
        # generated by theme/default.nix; sourced by tmux.conf
        set -g status-style "bg=${bar},fg=${fg}"
        set -g message-style "bg=${seg},fg=${fg}"
        set -g message-command-style "bg=${seg},fg=${fg}"
        set -g mode-style "bg=${green},fg=${bg}"
        set -g status-left '#[bg=${green},fg=${bg},bold] #S #[bg=${seg},fg=${blue},nobold] #H #[bg=${bar}]'
        set-window-option -g window-status-format "#[fg=${cyan},bg=${seg}] #I #[fg=${dim}]#W#[fg=${magenta}]#F #[bg=${bar}]"
        set-window-option -g window-status-current-format "#[fg=${bg},bg=${green},bold] #I #[fg=${fg},bg=${seg},nobold] #W#[fg=${yellow}]#F #[bg=${bar}]"
        set -g status-right "#[fg=${yellow},bg=${seg}] %H:%M #(${onlineScript})"
        set -g window-status-separator ""
        set -g pane-active-border-style "fg=${green}"
        set -g pane-border-style "fg=${muted}"
        set -g @online_icon "#[fg=${bar},bg=${green}] #[default]"
        set -g @offline_icon "#[fg=${bar},bg=${red}] #[default]"
      '';
      emacsColors = lib.concatStringsSep " " (
        map (k: ":${k} \"${c k}\"") (builtins.filter (k: k != "accent" && k != "bar" && k != "seg") (builtins.attrNames p))
        ++ [ ":accent \"${accent}\"" ]
      );
      btop = lib.concatStringsSep "\n" (
        lib.mapAttrsToList (k: v: "theme[${k}]=\"${v}\"") {
          main_bg = "";
          main_fg = fg;
          title = fg;
          hi_fg = blue;
          selected_bg = sel;
          selected_fg = fg;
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
      echo -n ${t.gtk.name} > $out/gtk-theme
      echo -n ${t.icons.name} > $out/icon-theme
      echo -n ${if t.dark then "prefer-dark" else "default"} > $out/color-scheme
      echo -n ${t.other} > $out/other

      # GTK: settings.ini and the GTK4/libadwaita override files
      cat > $out/gtk-settings.ini <<'EOF'
      ${gtkSettings}
      EOF
      ${
        if t.gtk.generated or false then
          ''
            # adw-gtk3 (GTK3) and libadwaita (GTK4) both read these named colors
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

      cat > $out/quickshell.json <<'EOF'
      { "bg": "${bg}", "fg": "${fg}", "muted": "${muted}", "accent": "${accent}", "warning": "${yellow}", "critical": "${red}" }
      EOF

      cat > $out/mako.conf <<'EOF'
      background-color=${bg}ee
      text-color=${fg}
      border-color=${accent}
      [urgency=critical]
      border-color=${red}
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
      selection-background = ${sel}
      selection-foreground = ${fg}
      ${lib.concatStringsSep "\n" (lib.imap0 (i: v: "palette = ${toString i}=${v}") ansi)}
      EOF

      cat > $out/hyprlock.conf <<'EOF'
      $bg = ${rgba bg "ff"}
      $fg = ${rgba fg "ff"}
      $accent = ${rgba accent "ff"}
      EOF

      # niri: included by ~/.config/niri/config.kdl, copied there by `theme`
      cat > $out/niri.kdl <<'EOF'
      layout {
          background-color "${bg}"
          border {
              active-color "${accent}"
              inactive-color "${muted}"
          }
      }
      EOF

      # desktop background: a quiet radial gradient in the theme's own colors,
      # shown by the swaybg user unit (the compositor color is only the fallback)
      magick -size 2880x1800 'radial-gradient:${bgAlt}-${bg}' -attenuate 0.08 +noise Gaussian -colorspace sRGB -depth 8 $out/wallpaper.png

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
      findutils
      gnugrep
      procps
      dconf
      mako
      libnotify
      tmux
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

      apply() {
        local name=$1 dir
        dir=$themes/$name
        [ -d "$dir" ] || { echo "unknown theme: $name" >&2; exit 1; }
        mkdir -p "$state" "$cfg/theme" "$cfg/btop/themes" "$cfg/gtk-3.0" "$cfg/gtk-4.0"
        echo -n "$name" > "$state/name"
        ln -sfn "$dir" "$cfg/theme/current"
        ln -sfn "$cfg/theme/current/btop.theme" "$cfg/btop/themes/current.theme"

        # GTK 3/4: settings.ini (real files so they stay writable) + dconf
        # (live for running apps, and the portal's color-scheme for libadwaita/Brave)
        # a user gtk.css overrides every GTK3 theme (the old hypr-theme wrote a
        # hardcoded one), so keep it absent
        rm -f "$cfg/gtk-3.0/gtk.css"
        [ -e "$dir/gtk-colors.css" ] && cp --no-preserve=mode "$dir/gtk-colors.css" "$cfg/gtk-3.0/gtk.css"
        old_icons=$(sed -n 's/^gtk-icon-theme-name=//p' "$cfg/gtk-3.0/settings.ini" 2>/dev/null || true)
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

        # running programs; every one of these is allowed to be absent
        # quickshell watches this file; written in place so the watch keeps its inode
        cat "$dir/quickshell.json" > "$cfg/theme/quickshell.json"
        pkill -SIGUSR1 kitty 2>/dev/null || true
        for sock in /tmp/tmux-"$(id -u)"/*; do
          [ -S "$sock" ] && tmux -S "$sock" source-file "$cfg/theme/current/tmux.conf" 2>/dev/null || true
        done
        pkill -SIGUSR2 ghostty 2>/dev/null || true
        makoctl reload 2>/dev/null || true
        systemctl --user try-restart swaybg.service 2>/dev/null || true
        # Qt reads the icon theme once at startup (QT_QPA_PLATFORMTHEME=gtk3): the bar restarts when it changes
        if [ "$old_icons" != "$(cat "$dir/icon-theme")" ]; then
          systemctl --user try-restart quickshell.service 2>/dev/null || true
        fi

        # niri reloads its config (and includes) when the file changes: a real,
        # freshly written file, since store files all carry the same mtime
        mkdir -p "$cfg/niri"
        cp --no-preserve=mode "$dir/niri.kdl" "$cfg/niri/theme.kdl.new"
        mv -f "$cfg/niri/theme.kdl.new" "$cfg/niri/theme.kdl"

        # Emacs daemon: reload the palette live
        if command -v emacsclient >/dev/null; then
          timeout 5 emacsclient --eval '(when (fboundp (quote my/apply-nix-theme)) (my/apply-nix-theme))' \
            >/dev/null 2>&1 || true
        fi
      }

      cmd=''${1:-current}
      case $cmd in
        list) ls "$themes" ;;
        current) current ;;
        set) apply "''${2:?theme name}" ;;
        apply) apply "$(current)" ;;
        toggle) apply "$(cat "$themes/$(current)/other")" ;;
        next)
          mapfile -t all < <(ls "$themes")
          cur=$(current)
          for i in "''${!all[@]}"; do
            if [ "''${all[$i]}" = "$cur" ]; then idx=$i; fi
          done
          apply "''${all[$(( (''${idx:-0} + 1) % ''${#all[@]} ))]}"
          ;;
        *) usage; exit 2 ;;
      esac
      [ "$cmd" = list ] || [ "$cmd" = current ] || notify-send -t 1500 "theme" "$(current)" 2>/dev/null || true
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
