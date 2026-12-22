{
  config,
  inputs,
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
  brand = { iconTheme = "simple-icons"; };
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

  elisp = name: icon: key: form: app name icon key "emacsclient -c -a emacs -e '${form}'";
  workspaces = map toString (lib.range 1 4);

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
            (submenu "Browser" "globe" "B" [
              (app "Brave" "brave" "B" "brave-origin" // brand)
              (app "Firefox" "firefoxbrowser" "F" "firefox" // brand)
              (app "Helium" "helium.svg" "H" "helium" // { iconTheme = "custom"; })
            ])
            ((submenu "Emacs" "edit_note" "E" [
              (app "New frame" "open_in_new" "E" "emacsclient -c -a emacs")
              (elisp "Agenda" "event" "A" "(progn (org-agenda nil \"a\") (delete-other-windows))")
              (submenu "Capture" "add_notes" "C" [
                (elisp "Todo" "check_box" "T" "(org-capture nil \"t\")")
                (elisp "Journal" "book" "J" "(org-capture nil \"j\")")
                (elisp "Note" "note" "N" "(org-capture nil \"n\")")
                (elisp "Idea" "lightbulb" "I" "(org-capture nil \"i\")")
              ])
              (submenu "Roam" "hub" "R" [
                (elisp "Find note" "search" "F" "(call-interactively (quote org-roam-node-find))")
                (elisp "Today" "today" "T" "(org-roam-dailies-goto-today)")
                (elisp "Log today" "edit_calendar" "L" "(org-roam-dailies-capture-today)")
              ])
              (elisp "Dashboard" "dashboard" "D" "(progn (my/show-dashboard) (delete-other-windows))")
              (elisp "Projects" "workspaces" "P" "(call-interactively (quote projectile-switch-project))")
              (elisp "Recent files" "history" "F" "(call-interactively (quote consult-recent-file))")
              (elisp "Feeds" "rss_feed" "N" "(elfeed)")
            ]) // { icon = "emacs.svg"; iconTheme = "custom"; })
            (app "Files" "folder" "F" "luciole")
            (submenu "Communication" "forum" "C" [
              (app "Telegram" "telegram" "T" "Telegram" // brand)
              (app "Signal" "signal" "S" "signal-desktop" // brand)
              (app "Matrix" "matrix" "M" "element-desktop" // brand)
              (app "Thunderbird" "thunderbird" "E" "thunderbird" // brand)
            ])
            (submenu "Window" "select_window" "W" [
              (keys "Maximize" "open_in_full" "M" "MetaLeft+KeyM")
              (keys "Fullscreen" "fullscreen" "F" "MetaLeft+KeyF")
              (keys "Snap right" "arrow_forward" "L" "MetaLeft+ShiftLeft+KeyL")
              (keys "Minimize" "minimize" "J" "MetaLeft+ShiftLeft+KeyJ")
              (keys "Close" "close" "Q" "MetaLeft+KeyQ")
              (keys "Show desktop" "desktop_windows" "D" "MetaLeft+KeyD")
              (keys "Snap left" "arrow_back" "H" "MetaLeft+ShiftLeft+KeyH")
            ])
            (submenu "Workspaces" "view_carousel" "S" (
              map (n: keys "Workspace ${n}" "counter_${n}" n "MetaLeft+Digit${n}") workspaces
              ++ [
                (submenu "Move window" "move_item" "M" (
                  map (n: keys "Move to ${n}" "counter_${n}" n "MetaLeft+ShiftLeft+Digit${n}") workspaces
                ))
              ]
            ))
            (submenu "Media" "play_circle" "A" [
              (item "Play / Pause" "play_pause" "P" (run "playerctl play-pause"))
              (item "Next" "skip_next" "N" (run "playerctl next"))
              (item "Mute / Unmute" "volume_off" "M" (run "wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle"))
              (item "Mic mute / unmute" "mic_off" "I" (run "wpctl set-mute @DEFAULT_AUDIO_SOURCE@ toggle"))
              (item "Previous" "skip_previous" "B" (run "playerctl previous"))
              (app "Psysonic" "psysonic.svg" "Y" "psysonic" // { iconTheme = "custom"; })
            ])
            (submenu "System" "settings" "X" [
              (item "Lock" "lock" "L" (run "loginctl lock-session"))
              (keys "Screenshot" "screenshot_region" "S" "MetaLeft+ShiftLeft+KeyS")
              (keys "Clipboard" "content_paste" "V" "MetaLeft+KeyV")
              (keys "Next theme" "palette" "T" "MetaLeft+ShiftLeft+KeyT")
              (item "Kando settings" "tune" "K" (run "kando --settings"))
              (submenu "Power" "power_settings_new" "P" [
                (item "Log out" "logout" "L" (run "labwc --exit"))
                (item "Suspend" "bedtime" "S" (run "systemctl suspend"))
                (item "Reboot" "restart_alt" "R" (run "systemctl reboot"))
                (item "Shut down" "power_off" "P" (run "systemctl poweroff"))
              ])
            ])
          ];
        };
      }
    ];
  };
  emacsIcon = pkgs.runCommand "kando-emacs.svg" { } ''
    d=$(tr '\n' ' ' <${pkgs-unstable.emacs-pgtk}/share/icons/hicolor/scalable/apps/emacs.svg |
      grep -o '<path[^>]*id="path4237"' | grep -o ' d="[^"]*"')
    echo "<svg xmlns='http://www.w3.org/2000/svg' viewBox='85 85 342 342'><path fill='currentColor'$d/></svg>" > $out
  '';
  psysonicIcon = pkgs.runCommand "kando-psysonic.svg" { } ''
    sed -e 's/fill:#ffffff/fill:currentColor/' -e 's/viewBox="[^"]*"/viewBox="-40 -32.6 195.5 195.5"/' ${inputs.psysonic}/public/p-small.svg > $out
  '';
  heliumIcon =
    pkgs.runCommand "kando-helium.svg"
      {
        nativeBuildInputs = [
          pkgs.imagemagick
          pkgs.potrace
        ];
      }
      ''
        magick ${pkgs.callPackage ../pkgs/helium.nix { }}/share/icons/hicolor/256x256/apps/helium.png \
          -background black -flatten -channel R -separate -threshold 60% -negate \
          -trim +repage -bordercolor white -border 8% -resize 1000% -threshold 50% pbm:- |
          potrace -s -o - - | sed 's/fill="#000000"/fill="currentColor"/' > $out
      '';
  seed = pkgs.writeText "kando-menus.json" (builtins.toJSON menus);
  settings = pkgs.writeText "kando-settings.json" (
    builtins.toJSON {
      inherit (kando) version;
      menuTheme = "flat";
      darkMenuTheme = "flat";
      trayIconFlavor = "none";
      hideSettingsButton = true;
      zoomFactor = 1.25;
      sameShortcutBehavior = "close";
      showIntroductionDialog = false;
      enableAchievements = false;
      enableAchievementNotifications = false;
      enableVersionCheck = false;
    }
  );
in
{
  home.packages = [ kando ];

  xdg.configFile = {
    "kando/menu-themes/flat/theme.json5".source = ./config/kando/flat/theme.json5;
    "kando/menu-themes/flat/theme.css".source = ./config/kando/flat/theme.css;
    "kando/icon-themes/custom/emacs.svg".source = emacsIcon;
    "kando/icon-themes/custom/helium.svg".source = heliumIcon;
    "kando/icon-themes/custom/psysonic.svg".source = psysonicIcon;
  };

  home.activation.kando = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    d=${config.xdg.configHome}/kando
    jq=${pkgs.jq}/bin/jq
    run mkdir -p "$d"
    if [ ! -e "$d/menus.json" ] || { [ -e "$d/menus.seed.json" ] &&
        [ "$($jq -S .menus "$d/menus.json")" = "$($jq -S .menus "$d/menus.seed.json")" ]; }; then
      run install -m644 ${seed} "$d/menus.json"
    fi
    run install -m644 ${seed} "$d/menus.seed.json"
    [ -s "$d/config.json" ] || run install -m644 ${settings} "$d/config.json"
    $jq -s '.[0] * .[1]' "$d/config.json" ${settings} > "$d/config.json.new"
    run mv "$d/config.json.new" "$d/config.json"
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
