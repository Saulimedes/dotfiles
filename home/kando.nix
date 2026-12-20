{
  config,
  lib,
  pkgs,
  pkgs-unstable,
  ...
}:
let
  kando = pkgs-unstable.kando;
  symbol = icon: {
    inherit icon;
    iconTheme = "material-symbols-rounded";
  };
  item =
    name: icon: key: actions:
    symbol icon
    // {
      type = "button";
      inherit name;
      selectWorkflow = {
        quickSelectKey = key;
        inherit actions;
      };
    };
  close = { type = "close-menu"; };
  run =
    command:
    [
      {
        type = "execute-command";
        inherit command;
        detached = true;
        isolated = false;
      }
      close
    ];
  app = name: icon: key: command: item name icon key (run "systemd-run --user --collect -q ${command}");
  keys =
    name: icon: key: hotkey:
    item name icon key [
      close
      {
        type = "simulate-hotkey";
        inherit hotkey;
      }
    ];
  submenu =
    name: icon: key: children:
    symbol icon
    // {
      type = "submenu";
      inherit name children;
      openWorkflow = {
        quickSelectKey = key;
        actions = [ ];
      };
      activateWorkflow = {
        quickSelectKey = "Backspace";
        actions = [ { type = "close-submenu"; } ];
      };
    };

  menus = {
    inherit (kando) version;
    collections = [ ];
    menus = [
      {
        shortcut = "";
        shortcutID = "main";
        useFixedPosition = false;
        fixedMenuPosition = {
          x = 0.5;
          y = 0.5;
        };
        root = symbol "apps" // {
          type = "root";
          name = "Main";
          activateWorkflow = {
            quickSelectKey = "Backspace";
            actions = [ close ];
          };
          children = [
            (app "Terminal" "terminal" "T" "kitty")
            (app "Browser" "globe" "B" "brave-origin")
            (app "Emacs" "edit_note" "E" "emacsclient -c -a emacs")
            (app "Files" "folder" "F" "luciole")
            (app "Mail" "mail" "M" "thunderbird")
            (submenu "Window" "select_window" "W" [
              (keys "Maximize" "open_in_full" "M" "MetaLeft+KeyM")
              (keys "Snap right" "arrow_forward" "L" "MetaLeft+ShiftLeft+KeyL")
              (keys "Minimize" "minimize" "J" "MetaLeft+ShiftLeft+KeyJ")
              (keys "Fullscreen" "fullscreen" "F" "MetaLeft+KeyF")
              (keys "Close" "close" "Q" "MetaLeft+KeyQ")
              (keys "Snap left" "arrow_back" "H" "MetaLeft+ShiftLeft+KeyH")
            ])
            (submenu "Media" "play_circle" "A" [
              (item "Play / Pause" "play_pause" "P" (run "playerctl play-pause"))
              (item "Next" "skip_next" "N" (run "playerctl next"))
              (item "Mute" "volume_off" "M" (run "wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle"))
              (item "Previous" "skip_previous" "B" (run "playerctl previous"))
            ])
            (submenu "System" "settings" "S" [
              (item "Lock" "lock" "L" (run "loginctl lock-session"))
              (keys "Screenshot" "screenshot_region" "S" "MetaLeft+ShiftLeft+KeyS")
              (keys "Clipboard" "content_paste" "V" "MetaLeft+KeyV")
              (keys "Next theme" "palette" "T" "MetaLeft+ShiftLeft+KeyT")
            ])
          ];
        };
      }
    ];
  };
  seed = pkgs.writeText "kando-menus.json" (builtins.toJSON menus);
in
{
  home.packages = [ kando ];

  home.activation.kandoMenus = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    f=${config.xdg.configHome}/kando/menus.json
    [ -e "$f" ] || run install -Dm644 ${seed} "$f"
  '';

  systemd.user.services.kando = {
    Unit = {
      Description = "Pie menu";
      PartOf = [ "graphical-session.target" ];
      After = [ "graphical-session.target" ];
      ConditionEnvironment = "WAYLAND_DISPLAY";
    };
    Service = {
      ExecStart = "${kando}/bin/kando";
      Restart = "on-failure";
      RestartSec = 2;
      Environment = [
        "XDG_CURRENT_DESKTOP=niri"
        "PATH=/run/current-system/sw/bin:/etc/profiles/per-user/${config.home.username}/bin:%h/.local/bin"
      ];
    };
    Install.WantedBy = [ "graphical-session.target" ];
  };
}
