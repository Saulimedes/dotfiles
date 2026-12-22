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
            ((submenu "Communication" "chat.svg" "C" [
              (app "Telegram" "telegram.svg" "T" "Telegram" // { iconTheme = "custom"; })
              (app "Signal" "signal" "S" "signal-desktop" // brand)
              (app "Matrix" "matrix.svg" "M" "element-desktop" // { iconTheme = "custom"; })
              (app "Thunderbird" "thunderbird" "E" "thunderbird" // brand)
            ]) // { iconTheme = "custom"; })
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
  svg = box: d: pkgs.writeText "kando-icon.svg" ''<svg xmlns="http://www.w3.org/2000/svg" viewBox="${box}"><path fill="currentColor" d="${d}"/></svg>'';
  chatIcon = pkgs.writeText "kando-chat.svg" ''<svg xmlns="http://www.w3.org/2000/svg" viewBox="-3.71 -3.71 31.43 31.43"><path fill="currentColor" fill-rule="evenodd" d="M12 2C6.48 2 2 6.03 2 11c0 2.4 1.05 4.58 2.75 6.2L3 22l4.9-2.2c1.3.4 2.7.7 4.1.7 5.52 0 10-4.03 10-9S17.52 2 12 2zM8 9.7a1.3 1.3 0 1 0 0 2.6 1.3 1.3 0 0 0 0-2.6zm4 0a1.3 1.3 0 1 0 0 2.6 1.3 1.3 0 0 0 0-2.6zm4 0a1.3 1.3 0 1 0 0 2.6 1.3 1.3 0 0 0 0-2.6z"/></svg>'';
  matrixIcon = svg "3 3 18 18" "M7.675 7.81v1.157h.033c.309-.443.683-.784 1.117-1.024.433-.245.936-.365 1.5-.365.54 0 1.033.107 1.481.314.448.208.785.582 1.02 1.108.254-.374.6-.706 1.034-.992.434-.287.95-.43 1.546-.43.453 0 .872.056 1.26.167.388.11.716.286.993.53.276.245.489.559.646.951.152.392.23.863.23 1.417v5.728h-2.349V11.52c0-.286-.01-.559-.032-.812a1.755 1.755 0 0 0-.18-.66 1.106 1.106 0 0 0-.438-.448c-.194-.11-.457-.166-.785-.166-.332 0-.6.064-.803.189a1.38 1.38 0 0 0-.48.499 1.946 1.946 0 0 0-.231.696 5.56 5.56 0 0 0-.06.785v4.768h-2.35v-4.8c0-.254-.004-.503-.018-.752a2.074 2.074 0 0 0-.143-.688 1.052 1.052 0 0 0-.415-.503c-.194-.125-.476-.19-.854-.19-.111 0-.259.024-.439.074-.18.051-.36.143-.53.282-.171.138-.319.337-.439.595-.12.259-.18.6-.18 1.02v4.966H5.46V7.81z";
  telegramIcon = svg "2.5 3 18 18" "M16.906 7.224c.1-.002.321.023.465.14a.506.506 0 0 1 .171.325c.016.093.036.306.02.472-.18 1.898-.962 6.502-1.36 8.627-.168.9-.499 1.201-.82 1.23-.696.065-1.225-.46-1.9-.902-1.056-.693-1.653-1.124-2.678-1.8-1.185-.78-.417-1.21.258-1.91.177-.184 3.247-2.977 3.307-3.23.007-.032.014-.15-.056-.212s-.174-.041-.249-.024c-.106.024-1.793 1.14-5.061 3.345-.48.33-.913.49-1.302.48-.428-.008-1.252-.241-1.865-.44-.752-.245-1.349-.374-1.297-.789.027-.216.325-.437.893-.663 3.498-1.524 5.83-2.529 6.998-3.014 3.332-1.386 4.025-1.627 4.476-1.635z";
  psysonicIcon = pkgs.runCommand "kando-psysonic.svg" { } ''
    sed -e 's/fill:#ffffff/fill:currentColor/' -e 's/viewBox="[^"]*"/viewBox="-95 -87.6 305.5 305.5"/' ${inputs.psysonic}/public/p-small.svg > $out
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
    "kando/icon-themes/custom/matrix.svg".source = matrixIcon;
    "kando/icon-themes/custom/chat.svg".source = chatIcon;
    "kando/icon-themes/custom/telegram.svg".source = telegramIcon;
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
