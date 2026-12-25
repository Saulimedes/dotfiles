{
  config,
  lib,
  pkgs,
  ...
}:
let
  bar = config.desktop.bar;
  sfwbar = pkgs.sfwbar.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./config/sfwbar/group-labels.patch ];
  });
  fcitxLayout = pkgs.writeShellScript "fcitx-layout" ''
    p=
    while :; do
      c=$(/run/current-system/sw/bin/fcitx5-remote -n 2>/dev/null)
      [ -n "$c" ] && [ "$c" != "$p" ] && echo "$c" && p=$c
      sleep 0.5
    done
  '';
  barConfig = builtins.replaceStrings [ "@edge@" "@fcitxLayout@" ] [ bar.edge "${fcitxLayout}" ] (builtins.readFile ./config/sfwbar/sfwbar.config);
  primaryRules = lib.optionalString (bar.output != null) (
    lib.concatMapStrings (id: "<windowRule identifier=\"${id}\" type=\"normal\"><action name=\"MoveToOutput\" output=\"${bar.output}\" /></windowRule>") [
      "[!m]*"
      "m[!e]*"
      "me[!n]*"
      "men[!u]*"
      "menu[!.]*"
    ]
  );
  barConfigFile = pkgs.writeText "sfwbar.config" barConfig;
  sfwbarPrimary = pkgs.writeShellScript "sfwbar-primary" ''
    out=${
      if bar.output != null then
        lib.escapeShellArg bar.output
      else
        "$(${pkgs.wlr-randr}/bin/wlr-randr | ${pkgs.gawk}/bin/awk '/^[^ ]/ { name = $1 } /Position: 0,0/ { print name; exit }')"
    }
    cfg=$XDG_RUNTIME_DIR/sfwbar.config
    if [ -n "$out" ]; then
      ${pkgs.gnused}/bin/sed "s/^  mirror = .*/  monitor = \"$out\"/" ${barConfigFile} > "$cfg"
    else
      cp ${barConfigFile} "$cfg"
    fi
    exec ${sfwbar}/bin/sfwbar -f "$cfg"
  '';
  # shared by the OSD watchers
  osdLib = ''
    id=0
    show() {
      id=$(${pkgs.libnotify}/bin/notify-send -a osd -p -r "$id" -t 1500 "$(printf '%-8s%12s' "$1" "$2")" "$3")
    }
    meter() {
      bar=
      for ((i = 0; i < 20; i++)); do
        if ((i < ($1 + 2) / 5)); then bar+=▌; else bar+=┊; fi
      done
    }
  '';
  volumeOsd = pkgs.writeShellScript "volume-osd" ''
    ${osdLib}
    get() { ${pkgs.wireplumber}/bin/wpctl get-volume "$1"; }
    sink=$(get @DEFAULT_AUDIO_SINK@) src=$(get @DEFAULT_AUDIO_SOURCE@)
    ${pkgs.pulseaudio}/bin/pactl subscribe | ${pkgs.gnugrep}/bin/grep --line-buffered -E "'change' on (sink|source) #" |
      while read -r _; do
        s=$(get @DEFAULT_AUDIO_SINK@) m=$(get @DEFAULT_AUDIO_SOURCE@)
        if [ "$s" != "$sink" ]; then
          sink=$s
          pct=$(echo "$s" | ${pkgs.gawk}/bin/awk '{ printf "%d", $2 * 100 + 0.5 }')
          case $s in
            *MUTED*) meter 0; show VOLUME MUTE "$bar" ;;
            *) meter "$pct"; show VOLUME "$pct%" "$bar" ;;
          esac
        elif [ "$m" != "$src" ]; then
          case "$m/$src" in
            *MUTED*/*MUTED*) ;;
            *MUTED*/*) meter 0; show MIC OFF "$bar" ;;
            */*MUTED*) meter 100; show MIC ON "$bar" ;;
          esac
          src=$m
        fi
      done
  '';
  layoutOsd = pkgs.writeShellScript "layout-osd" ''
    ${osdLib}
    ${fcitxLayout} | {
      read -r _
      while read -r layout; do
        case $layout in
          keyboard-deu) show LAYOUT DE "▶ DEUTSCH    ENGLISH" ;;
          *) show LAYOUT EN "  DEUTSCH  ▶ ENGLISH" ;;
        esac
      done
    }
  '';
  brightnessOsd = pkgs.writeShellScript "brightness-osd" ''
    ${osdLib}
    get() { ${pkgs.brightnessctl}/bin/brightnessctl -m -c backlight 2>/dev/null | ${pkgs.gawk}/bin/awk -F, '{ print $4 + 0; exit }'; }
    last=$(get)
    ${pkgs.coreutils}/bin/stdbuf -oL ${pkgs.systemd}/bin/udevadm monitor --udev --subsystem-match=backlight |
      while read -r _; do
        pct=$(get)
        if [ -z "$pct" ] || [ "$pct" = "$last" ]; then continue; fi
        last=$pct
        meter "$pct"
        show BRIGHT "$pct%" "$bar"
      done
  '';
  retroNotification = ''
    width=280
    font=Pixel Code 12
    text-alignment=center
    border-size=4
  '';
  path = "/run/current-system/sw/bin:/etc/profiles/per-user/${config.home.username}/bin:%h/.local/bin";
  wallpaper = "%h/.config/theme/current/wallpaper.png";
  lock = "${pkgs.swaylock}/bin/swaylock -f -C ${config.xdg.configHome}/theme/current/swaylock.conf";
  screen = state: "${pkgs.wlopm}/bin/wlopm --${state} *";
  screenOffIfLocked = pkgs.writeShellScript "screen-off-if-locked" ''
    ${pkgs.procps}/bin/pgrep -x swaylock >/dev/null && exec ${pkgs.wlopm}/bin/wlopm --off '*'
  '';

  lidScreen = pkgs.writeShellScript "lid-screen" ''
    closed() {
      ${pkgs.systemd}/bin/busctl get-property org.freedesktop.UPower /org/freedesktop/UPower org.freedesktop.UPower LidIsClosed 2>/dev/null
    }
    last=$(closed)
    ${pkgs.glib}/bin/gdbus monitor --system --dest org.freedesktop.UPower --object-path /org/freedesktop/UPower |
      while read -r _; do
        now=$(closed)
        [ "$now" = "$last" ] && continue
        last=$now
        if [ "$now" = "b false" ]; then
          ${pkgs.wlopm}/bin/wlopm --on '*'
        elif ${pkgs.systemd}/bin/systemd-ac-power && [ "$(${pkgs.wlopm}/bin/wlopm | wc -l)" -eq 1 ]; then
          ${pkgs.wlopm}/bin/wlopm --off '*'
        fi
      done
  '';
  bitwarden = "nngceckbapebfimnlniiiahkandclblb";
  tampermonkey = "dhdgffkkebhmkfjojejmpbldmpobfkfo";
  wallabagger = "gbmgphmejlcoihgedabhgjdkcahacjlj";

  braveExtensions = [
    bitwarden
    tampermonkey
    "cclelndahbckbenkjhflpdbgdldlbecc" # Get cookies.txt LOCALLY
    wallabagger
    "ponfpcnoihfmfllpaingbgckeeldkhle" # Enhancer for YouTube
    "gebbhagfogifgggkldgodflihgfeippi" # Return YouTube Dislike
    "mnjggcdmjocbbbhaepdhchncahnbgone" # SponsorBlock
  ];

  externalExtensions =
    dir: ids:
    map (id: {
      name = "${dir}/External Extensions/${id}.json";
      value.text = builtins.toJSON { external_update_url = "https://clients2.google.com/service/update2/crx"; };
    }) ids;

  extensionFiles = lib.listToAttrs (
    externalExtensions "BraveSoftware/Brave-Origin" braveExtensions
  );

  service =
    description: exec: extra:
    lib.recursiveUpdate {
      Unit = {
        Description = description;
        PartOf = [ "graphical-session.target" ];
        After = [ "graphical-session.target" ];
        ConditionEnvironment = "WAYLAND_DISPLAY";
      };
      Service = {
        ExecStart = exec;
        Restart = "on-failure";
        RestartSec = 2;
        Environment = [ "PATH=${path}" ];
      };
      Install.WantedBy = [ "graphical-session.target" ];
    } extra;
in
{
  options.desktop.bar = {
    edge = lib.mkOption {
      type = lib.types.enum [ "top" "bottom" ];
      default = "bottom";
    };
    primaryOnly = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = "show the bar only on the primary output: bar.output, else the one at position 0,0";
    };
    output = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      example = "HDMI-A-1";
      description = "connector name of the primary output for primaryOnly";
    };
  };

  config = {
  xdg.configFile = extensionFiles // {
    "labwc/rc.xml".text = builtins.replaceStrings [ "<!--@primaryRules@-->" ] [ primaryRules ] (builtins.readFile ./config/labwc/rc.xml);
    "labwc/menu.xml".source = ./config/labwc/menu.xml;
    "labwc/environment".source = ./config/labwc/environment;
    "labwc/autostart".source = ./config/labwc/autostart;
    "labwc/shutdown".source = ./config/labwc/shutdown;
    "sfwbar/sfwbar.config".source = barConfigFile;
    "sfwbar/battery.widget".source = ./config/sfwbar/battery.widget;
    "fuzzel/fuzzel.ini".text = ''
      include=${config.xdg.configHome}/theme/current/fuzzel.ini
      [main]
      font=sans-serif:size=11
      dpi-aware=no
      width=65
      lines=16
      icons-enabled=yes
      image-size-ratio=1
      prompt="> "
      horizontal-pad=8
      vertical-pad=4
      [border]
      radius=0
      width=1
    '';
    "mako/config".text = ''
      font=sans-serif 11
      border-size=2
      padding=10
      margin=8
      height=200
      default-timeout=6000
      max-visible=4
      anchor=top-right
      include=${config.xdg.configHome}/theme/current/mako.conf
      [app-name=osd]
      history=0
      ${retroNotification}
      [desktop-entry="org.freedesktop.network-manager-applet"]
      icons=0
      ${retroNotification}
    '';
  };

  xdg.dataFile."icons/hicolor/scalable/status/flag-us-symbolic.svg".source = ./config/icons/flag-us-symbolic.svg;
  xdg.dataFile."icons/hicolor/scalable/status/flag-de-symbolic.svg".source = ./config/icons/flag-de-symbolic.svg;

  xdg.dataFile."dbus-1/services/fr.emersion.mako.service".text = ''
    [D-BUS Service]
    Name=org.freedesktop.Notifications
    Exec=${pkgs.coreutils}/bin/false
    SystemdService=mako.service
  '';

  systemd.user.targets.labwc-session.Unit = {
    Description = "labwc session";
    BindsTo = [ "graphical-session.target" ];
    Wants = [ "graphical-session-pre.target" ];
    After = [ "graphical-session-pre.target" ];
  };

  systemd.user.services = {
    sfwbar = service "Panel" (if bar.primaryOnly then "${sfwbarPrimary}" else "${sfwbar}/bin/sfwbar") { Unit.StartLimitIntervalSec = 0; };
    mako = service "Notification daemon" "${pkgs.mako}/bin/mako" {
      Service = {
        Type = "dbus";
        BusName = "org.freedesktop.Notifications";
      };
    };
    volume-osd = service "Volume notifications" "${volumeOsd}" { };
    layout-osd = service "Layout notifications" "${layoutOsd}" { };
    brightness-osd = service "Brightness notifications" "${brightnessOsd}" { };
    swaybg = service "Wallpaper" "${pkgs.swaybg}/bin/swaybg -m fill -i ${wallpaper}" { Unit.StartLimitIntervalSec = 0; };
    lid-screen = service "Screen off on closed lid" "${lidScreen}" { };
    swayidle =
      service "Idle and lock"
        "${pkgs.swayidle}/bin/swayidle -w timeout 900 '${screenOffIfLocked}' resume '${screen "on"}' timeout 3600 '${lock}' timeout 4500 '${screen "off"}' resume '${screen "on"}' before-sleep '${lock}' after-resume '${screen "on"}' lock '${lock}'"
        { };
    cliphist =
      service "Clipboard history"
        "${pkgs.wl-clipboard}/bin/wl-paste --watch ${pkgs.cliphist}/bin/cliphist store"
        { };
    kanshi = service "Display profiles" "${pkgs.kanshi}/bin/kanshi" {
      Unit.ConditionPathExists = "%h/.config/kanshi/config";
    };
    hyprpolkitagent = service "Polkit agent" "${pkgs.hyprpolkitagent}/libexec/hyprpolkitagent" { };
  };

  programs.firefox = {
    enable = true;
    policies.ExtensionSettings."{446900e4-71c2-419f-a6a7-df9c091e268b}" = {
      installation_mode = "normal_installed";
      install_url = "https://addons.mozilla.org/firefox/downloads/latest/bitwarden-password-manager/latest.xpi";
      default_area = "navbar";
    };
    policies.DisableTelemetry = true;
    policies.DisableFirefoxStudies = true;
    policies.SearchEngines = {
      Add = [
        {
          Name = "Ecosia";
          URLTemplate = "https://www.ecosia.org/search?q={searchTerms}";
          SuggestURLTemplate = "https://ac.ecosia.org/autocomplete?q={searchTerms}&type=list";
        }
      ];
      Default = "Ecosia";
    };
    profiles.default = {
      extraConfig = builtins.readFile "${pkgs.arkenfox-userjs}/user.js" + ''
        user_pref("privacy.sanitize.sanitizeOnShutdown", false);
        user_pref("browser.formfill.enable", true);
        user_pref("datareporting.usage.uploadEnabled", false);
        user_pref("dom.private-attribution.submission.enabled", false);
        user_pref("privacy.globalprivacycontrol.enabled", true);
        user_pref("nimbus.rollouts.enabled", false);
        user_pref("browser.urlbar.quicksuggest.online.enabled", false);
        user_pref("browser.preferences.moreFromMozilla", false);
        user_pref("browser.vpn_promo.enabled", false);
        user_pref("keyword.enabled", true);
        user_pref("browser.startup.page", 1);
        user_pref("browser.startup.homepage", "about:blank");
        user_pref("general.config.obscure_value", 0);
        user_pref("browser.download.useDownloadDir", false);
        user_pref("browser.shell.checkDefaultBrowser", false);
        user_pref("browser.newtabpage.enabled", false);
        user_pref("sidebar.revamp", true);
        user_pref("sidebar.verticalTabs", true);
        user_pref("sidebar.visibility", "expand-on-hover");
        user_pref("sidebar.expandOnHover", true);
        user_pref("browser.tabs.inTitlebar", 0);
        user_pref("browser.uidensity", 1);
        user_pref("browser.compactmode.show", true);
        user_pref("identity.fxaccounts.toolbar.enabled", false);
        user_pref("browser.translations.enable", false);
        user_pref("browser.ai.control.default", "blocked");
        user_pref("browser.ai.control.sidebarChatbot", "blocked");
        user_pref("browser.ai.control.smartTabGroups", "blocked");
        user_pref("browser.ai.control.linkPreviewKeyPoints", "blocked");
        user_pref("browser.ai.control.pdfjsAltText", "blocked");
        user_pref("browser.ai.control.smartWindow", "blocked");
        user_pref("browser.ai.control.speechRecognition", "blocked");
        user_pref("browser.ai.control.translations", "blocked");
        user_pref("browser.ml.enable", false);
        user_pref("browser.ml.chat.enabled", false);
        user_pref("browser.ml.chat.page", false);
        user_pref("browser.ml.chat.menu", false);
        user_pref("browser.ml.linkPreview.enabled", false);
        user_pref("browser.tabs.groups.smart.enabled", false);
        user_pref("browser.tabs.groups.smart.userEnabled", false);
        user_pref("browser.smartwindow.enabled", false);
        user_pref("browser.search.visualSearch.featureGate", false);
        user_pref("extensions.ml.enabled", false);
        user_pref("pdfjs.enableAltText", false);
        user_pref("toolkit.legacyUserProfileCustomizations.stylesheets", true);
      '';
      userChrome = ''
        @import url("file://${config.xdg.configHome}/theme/current/firefox.css");
        #sidebar-button, #alltabs-button, #fxa-toolbar-menu-button, #nav-bar toolbarspring { display: none !important; }
      '';
      userContent = ''
        @import url("file://${config.xdg.configHome}/theme/current/firefox-content.css");
        * { scrollbar-width: none !important; }
      '';
    };
  };

  home.activation.thunderbirdTheme = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    for dir in ${config.xdg.configHome}/thunderbird/*/; do
      [ -e "$dir/prefs.js" ] || [ -e "$dir/times.json" ] || continue
      mkdir -p "$dir/chrome"
      for css in userChrome userContent; do
        echo '@import url("file://${config.xdg.configHome}/theme/current/thunderbird.css");' > "$dir/chrome/$css.css"
      done
      grep -qs legacyUserProfileCustomizations "$dir/user.js" \
        || echo 'user_pref("toolkit.legacyUserProfileCustomizations.stylesheets", true);' >> "$dir/user.js"
    done
  '';

  home.activation.bravePreferences = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    dir=${config.xdg.configHome}/BraveSoftware/Brave-Origin
    lock=$(readlink "$dir/SingletonLock" || true)
    if [ -z "$lock" ] || ! kill -0 "''${lock##*-}" 2>/dev/null; then
      mkdir -p "$dir/Default"
      prefs="$dir/Default/Preferences"
      [ -s "$prefs" ] || echo '{}' > "$prefs"
      ${pkgs.jq}/bin/jq -c '
        .brave.tabs.vertical_tabs_enabled = true
        | .brave.tabs.compact_horizontal_tabs = true
        | .brave.location_bar_is_wide = true
        | .extensions.pinned_extensions = ["${bitwarden}", "${wallabagger}"]
        | .omnibox.prevent_url_elisions = true
        | .extensions.theme.system_theme = 1
        | .brave.shields.twitter_embed_default = true
        | .brave.shields.linkedin_embed_default = true
        | .brave.shields.fb_embed_default = false
        | .brave.twitter_embed_default = true
        | .brave.linkedin_embed_default = true
        | .brave.fb_embed_default = false
      ' "$prefs" > "$prefs.new" && mv -f "$prefs.new" "$prefs"
    fi
  '';

  home.activation.heliumPreferences = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    dir=${config.xdg.configHome}/net.imput.helium
    lock=$(readlink "$dir/SingletonLock" || true)
    if [ -z "$lock" ] || ! kill -0 "''${lock##*-}" 2>/dev/null; then
      mkdir -p "$dir/Default"
      prefs="$dir/Default/Preferences"
      [ -s "$prefs" ] || echo '{}' > "$prefs"
      ${pkgs.jq}/bin/jq -c '.browser.custom_chrome_frame = false | .extensions.theme.system_theme = 1 | .helium.browser.layout = 2 | .helium.browser.rounded_frame = false | .helium.browser.show_avatar_button = false' "$prefs" > "$prefs.new" && mv -f "$prefs.new" "$prefs"
    fi
  '';

  programs.brave = {
    enable = true;
    package = null; # brave-origin is installed system-wide
    extensions = map (id: { inherit id; }) braveExtensions;
  };
  };
}
