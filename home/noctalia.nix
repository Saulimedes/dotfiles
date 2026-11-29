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
  '';
  files = [
    "mako.conf"
    "kitty.conf"
    "ghostty"
    "tmux.conf"
    "niri.kdl"
    "hyprlock.conf"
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
      widget_spacing = 6;
      capsule_group = map (g: { fill = "surface_container"; opacity = 0.8; padding = 10.0; widget_spacing = 10; } // g) [
        { id = "logo"; members = [ "launcher" ]; padding = 2.0; }
        { id = "ribbon"; members = [ "ribbon" ]; }
        { id = "input"; members = [ "keyboard_layout" "clipboard" ]; }
        { id = "status"; members = [ "updates" "mullvad" "network" "bluetooth" "volume" "battery" ]; }
        { id = "clock"; members = [ "clock" ]; }
        { id = "tools"; members = [ "shipyard" "pomodoro" "control-center" "layout" ]; }
      ];
      background_opacity = 0.82;
      radius = 0;
      margin_ends = 0;
      margin_edge = 0;
      concave_edge_corners = false;
      padding = 8;
      start = [ "group:logo" "workspaces" "group:ribbon" "tasks" ];
      center = [ ];
      end = [ "tray" "media" "group:input" "group:status" "group:clock" "group:tools" ];
    };
    widget = {
      launcher = {
        custom_image = "${pkgs.nixos-icons}/share/icons/hicolor/scalable/apps/nix-snowflake.svg";
        custom_image_colorize = true;
      };
      tray = {
        hidden = [ "nm-applet" "blueman" ];
        drawer = true;
      };
      keyboard_layout = {
        show_glyph = false;
        color = "on_surface_variant";
      };
      tasks.type = "local/taskbar:tasks";
      ribbon = {
        type = "luochen1990/niri-ribbon:ribbon";
        gaps = 6.0;
      };
      updates = {
        type = "dmopp/nixos-updates:updates";
        hide_when_up_to_date = true;
      };
      pomodoro.type = "adam-gassem/pomodoro-heatmap:widget";
      shipyard = {
        type = "ishan0121/shipyard:shipyard";
        show_stats = false;
      };
      mullvad = {
        type = "3dprogramin/mullvad:status";
        show_label = false;
      };
      layout.type = "local/taskbar:layout";
      workspaces = {
        label_source = "name";
        labels_only_when_occupied = true;
        scale = 1.25;
        active_pill_size = 1.5;
        occupied_color = "outline_variant";
        empty_color = "surface_container";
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
        "cleboost/ssh-launcher"
        "knyrps/nix-search"
        "dmopp/nixos-updates"
        "luochen1990/niri-ribbon"
        "adam-gassem/pomodoro-heatmap"
        "notfinaldev/web-search"
        "ishan0121/shipyard"
        "3dprogramin/mullvad"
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
      ];
    };
    plugin_settings = {
      "cleboost/ssh-launcher".terminal = "kitty";
      "dmopp/nixos-updates" = {
        flake_dir = "${config.home.homeDirectory}/dotfiles";
        update_command = "cd ~/dotfiles && nix flake update && sudo nixos-rebuild switch --flake .#$(hostname)";
        terminal = "kitty -e";
        check_packages = false;
        cleanup_button = false;
      };
      "notfinaldev/web-search".search_priority = "relevance";
      "ishan0121/shipyard".daemon_type = "podman";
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
      transition_duration = 250;
    };
    idle = {
      behavior_order = [ "lock" "suspend-on-battery" ];
      behavior = {
        lock = {
          action = "lock";
          enabled = true;
          timeout = 300;
        };
        screen-off.enabled = false;
        lock-and-suspend.enabled = false;
        suspend-on-battery = {
          action = "command";
          enabled = true;
          timeout = 1200;
          command = ''[ "$(cat /sys/class/power_supply/A*/online 2>/dev/null)" = 1 ] || systemctl suspend'';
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
        user = lib.listToAttrs (lib.imap0 template files) // {
          luciole = {
            input_path = "${lucioleColors}";
            output_path = "${config.xdg.configHome}/luciole/colors.toml";
          };
        };
      };
    };
  };
in
{
  xdg.configFile = {
    "noctalia/config.toml".source = (pkgs.formats.toml { }).generate "noctalia.toml" settings;
  }
  // lib.mapAttrs' (
    name: dir: lib.nameValuePair "noctalia/palettes/${name}.json" { source = "${dir}/palette.json"; }
  ) theme.built;

  home.file = {
    "Pictures/Wallpapers/noctalia.png".source = "${pkgs-unstable.noctalia}/share/noctalia/assets/noctalia-wallpaper.png";
  }
  // lib.mapAttrs' (
    name: dir: lib.nameValuePair "Pictures/Wallpapers/theme-${name}.png" { source = "${dir}/wallpaper.png"; }
  ) theme.built;

  home.packages = [ pkgs-unstable.noctalia pkgs-unstable.nix-search-tv ];
}
