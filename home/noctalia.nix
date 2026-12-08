{ config, lib, pkgs, pkgs-unstable, theme, ... }:
let
  rendered = "${config.xdg.configHome}/theme/rendered";
  communityPlugins = pkgs.fetchFromGitHub {
    owner = "noctalia-dev";
    repo = "community-plugins";
    rev = "e9d05419fda0bcc6a83a7f41a3b4b05f8d997e71";
    hash = "sha256-qGRmzupMBve0sqgLQBdaZD0rnLjwHyCIT36UvPHEJHM=";
  };
  plugins = pkgs.runCommand "noctalia-community-plugins" { } ''
    cp -r --no-preserve=mode ${communityPlugins} $out
    substituteInPlace $out/niri-ribbon/ribbon.luau --replace-fail "local width = 80" "local width = 36"
    substituteInPlace $out/daily-wallpaper/daily_wallpaper.luau --replace-fail 'return os.date("%Y-%m-%d")' 'return os.date("!%Y-%m-%d", os.time() - 8 * 3600)'
    # a restart mid-index left a .tmp behind that blocked indexing forever
    substituteInPlace $out/nix-search/service.luau \
      --replace-fail 'if noctalia.fileExists(keysPath .. ".tmp") then' 'if false then' \
      --replace-fail '"nix-search-tv print > "' '"exec 9> " .. shellQuote(keysPath .. ".lock") .. "; flock -n 9 || exit 0; nix-search-tv print > "'
  '';
  officialPlugins = pkgs.fetchFromGitHub {
    owner = "noctalia-dev";
    repo = "official-plugins";
    rev = "03ec8f1f6d9573f82205da4093833fb4cba6510e";
    hash = "sha256-fM+2bDECWEDKxoVwK5iKsnCRam3RuCllZNgUMjUYa48=";
  };
  # keeps secrets out of the clipboard history and makes the timed clear work
  officialPatched = pkgs.runCommand "noctalia-official-plugins" { } ''
    cp -r --no-preserve=mode ${officialPlugins} $out
    substituteInPlace $out/bitwarden/service.luau \
      --replace-fail 'noctalia.copyToClipboard(value, "text/plain;charset=utf-8")' \
        'noctalia.runAsync({ "sh", "-c", [[printf %s "$1" | ${pkgs.wl-clipboard}/bin/wl-copy --sensitive]], "sh", value })' \
      --replace-fail 'noctalia.copyToClipboard("", "text/plain;charset=utf-8")' \
        'noctalia.runAsync({ "${pkgs.wl-clipboard}/bin/wl-copy", "--clear" })'
  '';
  files = [
    "mako.conf"
    "kitty.conf"
    "ghostty"
    "tmux.conf"
    "niri.kdl"
    "btop.theme"
    "emacs.el"
    "gtk-colors.css"
  ];
  template = i: file: lib.nameValuePair (lib.replaceStrings [ "." ] [ "_" ] file) (
    {
      input_path = "${theme.generated.dark}/${file}";
      output_path = "${rendered}/${file}";
      index = i;
    }
    // lib.optionalAttrs (i == lib.length files - 1) { post_hook = "theme sync"; }
  );

  lucioleColors =
    let
      roles = [
        "primary" "on_primary" "primary_container" "on_primary_container"
        "secondary" "on_secondary" "secondary_container" "on_secondary_container"
        "tertiary" "on_tertiary" "tertiary_container" "on_tertiary_container"
        "error" "on_error" "error_container" "on_error_container"
        "surface" "on_surface" "on_surface_variant"
        "surface_container_low" "surface_container" "surface_container_high" "surface_container_highest"
        "outline_variant" "shadow" "scrim" "hover" "on_hover"
      ];
      section = name: mode: "[${name}]\n" + lib.concatMapStrings (r: "${r} = \"{{ colors.${r}.${mode}.hex }}\"\n") roles;
    in
    pkgs.writeText "luciole-colors.toml" (section "colors" "default" + section "dark" "dark" + section "light" "light");

  settings = {
    shell = {
      window_switcher = { style = "compact"; mru = true; };
      screenshot = {
        directory = "${config.home.homeDirectory}/Pictures/Screenshots";
        filename_pattern = "screenshot-%Y-%m-%d_%H-%M-%S";
      };
      launcher.dmenu.entry.emacs = {
        command = "emacs-buffers";
        exec = "emacs-jump {selection}";
        prefix = "buf";
        glyph = "file-text";
      };
      setup_wizard_enabled = false;
      clipboard_enabled = true;
      polkit_agent = false;
      font_family = "Inter";
      animation.speed = 1.5;
      disable_mipmaps = true;
      screen_corners = {
        enabled = true;
        size = 10;
      };
    };
    bar.default = {
      position = "top";
      thickness = 36;
      font_weight = 400;
      capsule_thickness = 0.556;
      widget_spacing = 12;
      capsule_group = map (g: g // { members = [ "bracket_left" ] ++ g.members ++ [ "bracket_right" ]; opacity = 0.0; padding = 0.0; widget_spacing = 7; }) [
        { id = "ribbon"; members = [ "ribbon" ]; }
        { id = "input"; members = [ "keyboard_layout" "clipboard" ]; }
        { id = "status"; members = [ "mullvad" "online" "network" "bluetooth" "volume" "battery" ]; }
        { id = "clock"; members = [ "clock" ]; }
        { id = "tools"; members = [ "pomodoro" "control-center" "layout" ]; }
      ];
      background_opacity = 1.0;
      radius = 0;
      margin_ends = 0;
      margin_edge = 0;
      concave_edge_corners = false;
      padding = 8;
      start = [ "workspaces" "tasks" ];
      center = [ ];
      end = [ "tray" "media" "group:input" "group:ribbon" "group:status" "group:clock" "group:tools" ];
    };
    widget = {
      tray = {
        hidden = [ "nm-applet" "blueman" ];
        drawer = true;
      };
      keyboard_layout = {
        show_glyph = false;
        color = "on_surface_variant";
      };
      bracket_left = {
        type = "text";
        text = "[";
        color = "primary";
        font_family = "BerkeleyMono Nerd Font";
      };
      bracket_right = {
        type = "text";
        text = "]";
        color = "primary";
        font_family = "BerkeleyMono Nerd Font";
      };
      tasks.type = "local/taskbar:tasks";
      online.type = "local/online:warning";
      ribbon = {
        type = "luochen1990/niri-ribbon:ribbon";
        gaps = 6.0;
      };
      pomodoro.type = "adam-gassem/pomodoro-heatmap:widget";
      mullvad = {
        type = "3dprogramin/mullvad:status";
        show_label = false;
      };
      layout.type = "local/taskbar:layout";
      workspaces = {
        label_source = "name";
        labels_only_when_occupied = true;
        scale = 1.25;
        inactive_pill_size = 0.3;
        active_pill_size = 2.2;
        occupied_color = "outline_variant";
        empty_color = "outline_variant";
      };
      media.hide_when_no_media = true;
      network = {
        show_label = false;
        actions.right = "exec nm-connection-editor";
      };
      volume.actions.right = "exec pavucontrol";
      clock = {
        format = "{:%H:%M}";
        font_weight = 500;
      };
    };
    keybinds = {
      up = [ "Up" "Ctrl+p" ];
      down = [ "Down" "Ctrl+n" ];
    };
    backdrop.enabled = true;
    calendar.enabled = true;
    plugins = {
      enabled = [
        "local/taskbar"
        "local/online"
        "cleboost/ssh-launcher"
        "knyrps/nix-search"
        "luochen1990/niri-ribbon"
        "adam-gassem/pomodoro-heatmap"
        "notfinaldev/web-search"
        "3dprogramin/mullvad"
        "nzlov/daily-wallpaper"
        "dunarand/tmux-provider"
        "nightwatch75/file-search"
        "noctalia/bitwarden"
      ];
      auto_update = "none";
      source = [
        {
          name = "local";
          kind = "path";
          location = "${./config/noctalia-plugins}";
          enabled = true;
        }
        {
          name = "pinned";
          kind = "path";
          location = "${plugins}";
          enabled = true;
        }
        {
          name = "pinned-official";
          kind = "path";
          location = "${officialPatched}";
          enabled = true;
        }
      ];
    };
    plugin_settings = {
      "cleboost/ssh-launcher".terminal = "kitty";
      "notfinaldev/web-search".search_priority = "relevance";
      "noctalia/bitwarden" = {
        vault_timeout = "30";
        clear_clipboard_seconds = 30;
      };
    };
    wallpaper = {
      transition = [ "fade" ];
      transition_duration = 400;
      enabled = true;
      directory = "${config.home.homeDirectory}/Pictures/Wallpapers";
    };
    notification.enable_daemon = false;
    desktop_widgets.enabled = false;
    weather.enabled = false;
    audio.enable_sounds = false;
    brightness.minimum_brightness = 0.01;
    location = {
      custom_schedule = true;
      sunrise = "07:00";
      sunset = "20:00";
    };
    control_center = {
      shortcuts = map (type: { inherit type; }) [ "wifi" "bluetooth" "caffeine" "nightlight" ];
      calendar.show_week_numbers = true;
    };
    lockscreen = {
      enabled = true;
      lock_before_suspend = true;
      transition = [ "fade" ];
      transition_duration = 200;
      blurred_desktop = true;
      blur_intensity = 1.0;
      tint_intensity = 0.12;
    };
    idle = {
      behavior_order = [ "lock" "suspend-on-battery" ];
      behavior = {
        lock = {
          action = "lock";
          enabled = true;
          timeout = 1200;
        };
        screen-off.enabled = false;
        lock-and-suspend.enabled = false;
        suspend-on-battery = {
          action = "command";
          enabled = true;
          timeout = 1200;
          command = "if grep -qs Discharging /sys/class/power_supply/BAT*/status; then systemctl suspend; fi";
        };
      };
    };
    hooks.theme_mode_changed = [ "theme sync" ];
    theme = {
      source = "custom";
      custom_palette = theme.default;
      mode = "dark";
      templates = {
        enable_community_templates = true;
        community_ids = [ "brave-origin" "telegram" "bat" "thunderbird" "libreoffice" "lsd" "opencode" "claude-code" "tmux" ];
        user = lib.listToAttrs (lib.imap0 template files) // {
          luciole = {
            input_path = "${lucioleColors}";
            output_path = "${config.xdg.configHome}/luciole/colors.toml";
          };
        };
      };
    };
  };

  # labwc variant: without the niri-only ribbon and window list
  labwcSettings = lib.recursiveUpdate (settings // {
    widget = removeAttrs settings.widget [ "tasks" "layout" "ribbon" ] // {
      tasks.type = "local/taskbar:labwc";
      show_desktop = {
        type = "custom_button";
        glyph = "device-desktop";
        tooltip = "Show desktop";
        actions.left = "exec ~/.local/bin/labwc-show-desktop";
      };
    };
  }) {
    bar.default = {
      capsule_group = map (g: g // { members = map (m: if m == "layout" then "show_desktop" else m) g.members; }) (
        lib.filter (g: g.id != "ribbon") settings.bar.default.capsule_group
      );
      start = [ "workspaces" "tasks" ];
      end = lib.remove "group:ribbon" settings.bar.default.end;
    };
    plugins.enabled = lib.remove "luochen1990/niri-ribbon" settings.plugins.enabled;
  };
  umbrielSettings = lib.recursiveUpdate (labwcSettings // {
    widget = labwcSettings.widget // { workspaces.type = "local/taskbar:umbriel-workspaces"; };
  }) {
    widget.layout.type = "local/taskbar:umbriel-layout";
    shell.corner_radius_scale = 0.35;
    shell.panel = {
      shadow = false;
      borders = true;
      border_width = 2;
      border_color = "on_surface_variant";
    };
    bar.default.capsule_group = map (
      g: g // { members = map (m: if m == "show_desktop" then "layout" else m) g.members; }
    ) labwcSettings.bar.default.capsule_group;
  };

  ewmSettings = lib.recursiveUpdate (labwcSettings // {
    widget = removeAttrs labwcSettings.widget [ "show_desktop" ];
  }) {
    bar.default = {
      capsule_group = map (g: g // { members = lib.remove "show_desktop" g.members; }) labwcSettings.bar.default.capsule_group;
      start = [ "tasks" ];
    };
  };

  toml = name: value: (pkgs.formats.toml { }).generate name value;
in
{
  xdg.configFile = {
    "noctalia/config.toml".source = toml "noctalia.toml" settings;
    "noctalia-labwc/noctalia/config.toml".source = toml "noctalia-labwc.toml" labwcSettings;
    "noctalia-umbriel/noctalia/config.toml".source = toml "noctalia-umbriel.toml" umbrielSettings;
    "noctalia-ewm/noctalia/config.toml".source = toml "noctalia-ewm.toml" ewmSettings;
  }
  // lib.mapAttrs' (
    name: dir: lib.nameValuePair "noctalia/palettes/${name}.json" { source = "${dir}/palette.json"; }
  ) theme.built
  // lib.mapAttrs' (
    name: dir: lib.nameValuePair "noctalia-labwc/noctalia/palettes/${name}.json" { source = "${dir}/palette.json"; }
  ) theme.built
  // lib.mapAttrs' (
    name: dir: lib.nameValuePair "noctalia-umbriel/noctalia/palettes/${name}.json" { source = "${dir}/palette.json"; }
  ) theme.built
  // lib.mapAttrs' (
    name: dir: lib.nameValuePair "noctalia-ewm/noctalia/palettes/${name}.json" { source = "${dir}/palette.json"; }
  ) theme.built;

  home.file = {
    "Pictures/Wallpapers/noctalia.png".source = "${pkgs-unstable.noctalia}/share/noctalia/assets/noctalia-wallpaper.png";
  }
  // lib.mapAttrs' (
    name: dir: lib.nameValuePair "Pictures/Wallpapers/theme-${name}.png" { source = "${dir}/wallpaper.png"; }
  ) theme.built;

  home.packages = [ pkgs-unstable.noctalia pkgs-unstable.nix-search-tv pkgs.bitwarden-cli pkgs.wtype ];
}
