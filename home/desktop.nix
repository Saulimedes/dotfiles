{
  config,
  lib,
  pkgs,
  ...
}:
let
  path = "/run/current-system/sw/bin:/etc/profiles/per-user/${config.home.username}/bin:%h/.local/bin";
  wallpaper = "%h/.config/theme/current/wallpaper.png";
  lock = "${pkgs.swaylock}/bin/swaylock -f -C ${config.xdg.configHome}/theme/current/swaylock.conf";

  bitwarden = "nngceckbapebfimnlniiiahkandclblb";
  tampermonkey = "dhdgffkkebhmkfjojejmpbldmpobfkfo";

  braveExtensions = [
    bitwarden
    tampermonkey
    "cclelndahbckbenkjhflpdbgdldlbecc" # Get cookies.txt LOCALLY
    "gbmgphmejlcoihgedabhgjdkcahacjlj" # Wallabagger
    "ponfpcnoihfmfllpaingbgckeeldkhle" # Enhancer for YouTube
    "gebbhagfogifgggkldgodflihgfeippi" # Return YouTube Dislike
    "mnjggcdmjocbbbhaepdhchncahnbgone" # SponsorBlock
  ];

  # uBlock Origin ships with Helium
  heliumExtensions = [
    bitwarden
    tampermonkey
    "gcknhkkoolaabfmlnjonogaaifnjlfnp" # FoxyProxy
    "ngijfjcimmlajolmohfpjegneedaflpm" # Teams Caffeine
  ];

  externalExtensions =
    dir: ids:
    map (id: {
      name = "${dir}/External Extensions/${id}.json";
      value.text = builtins.toJSON { external_update_url = "https://clients2.google.com/service/update2/crx"; };
    }) ids;

  extensionFiles = lib.listToAttrs (
    externalExtensions "BraveSoftware/Brave-Origin" braveExtensions
    ++ externalExtensions "net.imput.helium" heliumExtensions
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
  xdg.configFile = extensionFiles // {
    "labwc/rc.xml".source = ./config/labwc/rc.xml;
    "labwc/menu.xml".source = ./config/labwc/menu.xml;
    "labwc/environment".source = ./config/labwc/environment;
    "labwc/autostart".source = ./config/labwc/autostart;
    "labwc/shutdown".source = ./config/labwc/shutdown;
    "sfwbar/sfwbar.config".source = ./config/sfwbar/sfwbar.config;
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
      default-timeout=6000
      max-visible=4
      anchor=top-right
      include=${config.xdg.configHome}/theme/current/mako.conf
    '';
  };

  systemd.user.targets.labwc-session.Unit = {
    Description = "labwc session";
    BindsTo = [ "graphical-session.target" ];
    Wants = [ "graphical-session-pre.target" ];
    After = [ "graphical-session-pre.target" ];
  };

  systemd.user.services = {
    sfwbar = service "Panel" "${pkgs.sfwbar}/bin/sfwbar" { Unit.StartLimitIntervalSec = 0; };
    mako = service "Notification daemon" "${pkgs.mako}/bin/mako" { };
    swaybg = service "Wallpaper" "${pkgs.swaybg}/bin/swaybg -m fill -i ${wallpaper}" { Unit.StartLimitIntervalSec = 0; };
    swayidle =
      service "Idle and lock"
        "${pkgs.swayidle}/bin/swayidle -w timeout 600 '${lock}' before-sleep '${lock}' lock '${lock}'"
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
    profiles.default = {
      extraConfig = builtins.readFile "${pkgs.arkenfox-userjs}/user.js" + ''
        user_pref("privacy.sanitize.sanitizeOnShutdown", false);
        user_pref("keyword.enabled", true);
        user_pref("browser.startup.page", 1);
        user_pref("browser.shell.checkDefaultBrowser", false);
        user_pref("browser.newtabpage.enabled", false);
        user_pref("sidebar.revamp", true);
        user_pref("sidebar.verticalTabs", true);
        user_pref("browser.tabs.inTitlebar", 1);
        user_pref("toolkit.legacyUserProfileCustomizations.stylesheets", true);
      '';
      userChrome = ''@import url("file://${config.xdg.configHome}/theme/current/firefox.css");'';
      userContent = ''@import url("file://${config.xdg.configHome}/theme/current/firefox-content.css");'';
    };
  };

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

  programs.brave = {
    enable = true;
    package = null; # brave-origin is installed system-wide
    extensions = map (id: { inherit id; }) braveExtensions;
  };
}
