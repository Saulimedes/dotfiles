# Runtime-switchable themes.
#
# Every theme is generated at build time into one directory in the store
# (colors for waybar, mako, kitty, ghostty, hyprland, hyprlock, btop, Emacs, GTK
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

  mkTheme =
    name: t:
    let
      p = readScheme t.scheme;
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
      emacsColors = lib.concatStringsSep " " (
        map (k: ":${k} \"${c k}\"") (builtins.attrNames p)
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
      gtkdir=${t.gtk.package}/share/themes/${t.gtk.name}
      ln -s $gtkdir/gtk-4.0 $out/gtk-4.0 || true

      cat > $out/waybar.css <<'EOF'
      @define-color bg ${bg};
      @define-color fg ${fg};
      @define-color muted ${muted};
      @define-color accent ${blue};
      @define-color warning ${yellow};
      @define-color critical ${red};
      EOF

      cat > $out/mako.conf <<'EOF'
      background-color=${bg}ee
      text-color=${fg}
      border-color=${blue}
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
      url_color ${blue}
      active_border_color ${blue}
      inactive_border_color ${muted}
      active_tab_foreground ${bg}
      active_tab_background ${blue}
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
      $accent = ${rgba blue "ff"}
      EOF

      # consumed by the `theme` script over the Hyprland socket
      echo -n ${noHash blue} > $out/hypr-active
      echo -n ${noHash muted} > $out/hypr-inactive
      echo -n ${noHash bg} > $out/hypr-bg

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
      socat
      mako
      libnotify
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
        mkdir -p "$state" "$cfg/theme" "$cfg/waybar" "$cfg/btop/themes" "$cfg/gtk-3.0" "$cfg/gtk-4.0"
        echo -n "$name" > "$state/name"
        ln -sfn "$dir" "$cfg/theme/current"
        ln -sfn "$cfg/theme/current/waybar.css" "$cfg/waybar/colors.css"
        ln -sfn "$cfg/theme/current/btop.theme" "$cfg/btop/themes/current.theme"

        # GTK 3/4: settings.ini (real files so they stay writable) + dconf
        # (live for running apps, and the portal's color-scheme for libadwaita/Brave)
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
        pkill -SIGUSR2 waybar 2>/dev/null || true
        pkill -SIGUSR1 kitty 2>/dev/null || true
        pkill -SIGUSR2 ghostty 2>/dev/null || true
        makoctl reload 2>/dev/null || true
        systemctl --user try-restart swaybg.service 2>/dev/null || true

        # Hyprland: hyprctl keyword can't set options under the Lua config
        # parser, so eval a hl.config() call through the IPC socket.
        runtime="''${XDG_RUNTIME_DIR:-/run/user/$(id -u)}"
        sig=''${HYPRLAND_INSTANCE_SIGNATURE:-}
        if [ -z "$sig" ] && [ -d "$runtime/hypr" ]; then
          sig=$(find "$runtime/hypr" -mindepth 1 -maxdepth 1 -printf '%f\n' | head -1)
        fi
        sock="$runtime/hypr/$sig/.socket.sock"
        if [ -S "$sock" ]; then
          printf '%s' "dispatch hl.config({general = {[\"col.active_border\"] = \"rgba($(cat "$dir/hypr-active")ff)\", [\"col.inactive_border\"] = \"rgba($(cat "$dir/hypr-inactive")aa)\"}, misc = {background_color = 0xff$(cat "$dir/hypr-bg")}})" \
            | socat - UNIX-CONNECT:"$sock" >/dev/null 2>&1 || true
        fi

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
