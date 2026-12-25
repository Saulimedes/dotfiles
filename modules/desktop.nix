{
  config,
  lib,
  pkgs,
  inputs,
  pkgs-unstable,
  ...
}:
let
  heliumPackage = pkgs.callPackage ../pkgs/helium.nix {
    policies = {
      NewTabPageLocation = "about:blank";
      DefaultBrowserSettingEnabled = false;
      DefaultSearchProviderEnabled = true;
      DefaultSearchProviderName = "Ecosia";
      DefaultSearchProviderKeyword = "ecosia.org";
      DefaultSearchProviderSearchURL = "https://www.ecosia.org/search?q={searchTerms}";
      DefaultSearchProviderSuggestURL = "https://ac.ecosia.org/autocomplete?q={searchTerms}&type=list";
    };
  };
  greeter = pkgs-unstable.noctalia-greeter;
  cursor = pkgs.callPackage ../theme/thedot-cursor.nix { };
  theme = import ../theme { inherit pkgs lib; };
  greeterBase = (pkgs.formats.toml { }).generate "greeter-base.toml" {
    keyboard = { inherit (config.services.xserver.xkb) layout variant options; };
    cursor = {
      theme = "TheDot-Light";
      size = 24;
      path = "${cursor}/share/icons";
    };
  };
  greeterThemes = pkgs.runCommand "greeter-themes" { } ''
    mkdir $out
    for t in ${theme.collection}/*; do
      cat ${greeterBase} "$t/greeter.toml" > "$out/''${t##*/}.toml"
    done
  '';
  themeState = "${config.users.users.becker.home}/.local/state/theme/name";
in
{
  imports = [ ./labwc.nix ];

  services.greetd = {
    enable = true;
    settings.default_session.command = lib.concatStringsSep " " [
      "${pkgs.coreutils}/bin/env"
      "XDG_DATA_DIRS=${config.services.displayManager.sessionData.desktops}/share:/run/current-system/sw/share"
      "${greeter}/bin/noctalia-greeter-session"
    ];
  };
  systemd.tmpfiles.settings."10-noctalia-greeter" = {
    "/var/lib/noctalia-greeter".d = {
      user = "greeter";
      group = "greeter";
      mode = "0750";
    };
  };
  systemd.services.greeter-theme = {
    wantedBy = [ "multi-user.target" ];
    before = [ "greetd.service" ];
    restartTriggers = [ greeterThemes ];
    serviceConfig = {
      Type = "oneshot";
      TimeoutStartSec = 10;
    };
    script = ''
      themes=/etc/noctalia-greeter/themes
      name=
      if [[ -f ${themeState} && ! -L ${themeState} ]]; then
        name=$(head -c 64 ${themeState})
      fi
      [[ $name =~ ^[a-z0-9-]+$ && -e $themes/$name.toml ]] || name=${theme.default}
      ln -sfn "$themes/$name.toml" /var/lib/noctalia-greeter/greeter.toml
    '';
  };
  systemd.paths.greeter-theme = {
    wantedBy = [ "multi-user.target" ];
    pathConfig.PathChanged = themeState;
  };
  programs.thunderbird = {
    enable = true;
    policies.DisableTelemetry = true;
    # smartcard keys are only usable through the system gpg
    policies.Preferences."mail.openpgp.allow_external_gnupg" = {
      Value = true;
      Status = "default";
    };
    policies.Preferences."mail.tabs.drawInTitlebar" = {
      Value = true;
      Status = "default";
    };
    policies.ExtensionSettings =
      let
        atn = slug: "https://addons.thunderbird.net/thunderbird/downloads/latest/${slug}/latest.xpi";
        addon = install_url: {
          installation_mode = "normal_installed";
          inherit install_url;
        };
      in
      {
        "compactHeaders@dillinger" = addon (atn "compact-headers");
        "nostalgy@opto.one" = addon (atn "nostalgy_ng");
        # last release with a Thunderbird build
        "uBlock0@raymondhill.net" = addon "https://github.com/gorhill/uBlock/releases/download/1.66.0/uBlock0_1.66.0.thunderbird.xpi";
        "quickFilters@axelg.com".installation_mode = "blocked";
        "sendlater3@kamens.us".installation_mode = "blocked";
        "emoji@ganss.org" = addon (atn "emojiaddin");
        "dkim_verifier@pl" = addon (atn "dkim-verifier");
        "{4753278b-acea-4b2b-a111-1fc9450d239d}" = addon (atn "betterunsubscribe");
      };
  };

  environment.etc =
    let
      blankTab.NewTabPageLocation = "about:blank";
    in
    {
      "noctalia-greeter/themes".source = greeterThemes;
      "chromium/policies/managed/newtab.json".text = builtins.toJSON blankTab;
      "brave/policies/managed/dotfiles.json".text = builtins.toJSON (
        blankTab
        // {
          DefaultSearchProviderEnabled = true;
          PromptForDownloadLocation = true;
          DefaultSearchProviderName = "Brave";
          DefaultSearchProviderSearchURL = "https://search.brave.com/search?q={searchTerms}";
          DefaultSearchProviderSuggestURL = "https://search.brave.com/api/suggest?q={searchTerms}";
          BraveShieldsEnabled = true;
          BraveWaybackMachineEnabled = true;
          BraveAIChatEnabled = false;
          BraveNewsDisabled = true;
          BraveP3AEnabled = false;
          BravePlaylistEnabled = false;
          BraveRewardsDisabled = true;
          BraveSpeedreaderEnabled = false;
          BraveStatsPingEnabled = false;
          BraveTalkDisabled = true;
          BraveVPNDisabled = true;
          BraveWalletDisabled = true;
          BraveWebDiscoveryEnabled = false;
          TorDisabled = true;
        }
      );
    };

  services.accounts-daemon.enable = true;
  services.gnome.gnome-keyring.enable = true;
  security.pam.services.greetd.enableGnomeKeyring = true;

  security.rtkit.enable = true;
  services.pipewire = {
    enable = true;
    alsa.enable = true;
    pulse.enable = true;
    wireplumber.enable = true;
  };
  hardware.bluetooth = {
    enable = true;
    powerOnBoot = false;
  };
  services.blueman.enable = true;

  xdg.portal.extraPortals = [ pkgs.xdg-desktop-portal-gtk ];
  services.flatpak.enable = true;
  programs.dconf.enable = true;

  xdg.mime.defaultApplications = {
    "text/plain" = "emacsclient.desktop";
    "text/markdown" = "emacsclient.desktop";
    "application/json" = "emacsclient.desktop";
    "application/x-shellscript" = "emacsclient.desktop";
    "x-scheme-handler/http" = "brave-origin.desktop";
    "x-scheme-handler/https" = "brave-origin.desktop";
    "text/html" = "brave-origin.desktop";
    "inode/directory" = "dev.noctalia.luciole.desktop";
  };

  # chromium only honours ~/.XCompose through an input method
  i18n.inputMethod = {
    enable = true;
    type = "fcitx5";
    fcitx5.waylandFrontend = true;
    fcitx5.ignoreUserConfig = true;
    fcitx5.settings.inputMethod = {
      GroupOrder."0" = "Default";
      "Groups/0" = {
        Name = "Default";
        "Default Layout" = "eng";
        DefaultIM = "keyboard-deu";
      };
      "Groups/0/Items/0".Name = "keyboard-eng";
      "Groups/0/Items/1".Name = "keyboard-deu";
    };
    fcitx5.settings.globalOptions = {
      Behavior.ShareInputState = "All";
      "Behavior/DisabledAddons"."0" = "notificationitem";
      # default is lone Shift_L
      Hotkey.AltTriggerKeys = "";
      "Hotkey/TriggerKeys" = {
        "0" = "Alt+Shift_L";
        "1" = "Shift+Alt_L";
        # no Shift+Shift_*: fcitx matches a lone Shift too
      };
    };
  };

  systemd.user.services.fcitx5 = {
    description = "Input method";
    partOf = [ "graphical-session.target" ];
    after = [ "graphical-session.target" ];
    wantedBy = [ "graphical-session.target" ];
    environment = {
      XKB_CONFIG_ROOT = config.services.xserver.xkb.dir;
      SKIP_FCITX_USER_PATH = "1";
    };
    serviceConfig = {
      ExecStart = "${config.i18n.inputMethod.package}/bin/fcitx5 --replace";
      Restart = "on-failure";
    };
  };

  environment.sessionVariables = {
    NIXOS_OZONE_WL = "1";
    MOZ_ENABLE_WAYLAND = "1";
    QT_QPA_PLATFORM = "wayland;xcb";
    SDL_VIDEODRIVER = "wayland";
  };

  programs.nm-applet = {
    enable = true;
    indicator = true;
  };

  fonts = {
    enableDefaultPackages = true;
    packages = with pkgs; [
      noto-fonts
      noto-fonts-cjk-sans
      noto-fonts-color-emoji
      liberation_ttf
      fira-code
      jetbrains-mono
      nerd-fonts.jetbrains-mono
      nerd-fonts.symbols-only
      inter
    ];
    fontconfig.defaultFonts = {
      monospace = [
        "OpenMono Nerd"
        "JetBrainsMono Nerd Font"
      ];
      sansSerif = [ "Noto Sans" ];
      serif = [ "Noto Serif" ];
      emoji = [ "Noto Color Emoji" ];
    };
  };

  environment.systemPackages = with pkgs; [
    wl-clipboard
    wlr-randr
    wdisplays
    greeter
    inputs.luciole.packages.${pkgs.stdenv.hostPlatform.system}.default
    cursor
    grim
    slurp
    brightnessctl
    playerctl
    wev
    glib
    libnotify
    wiremix

    kitty
    ghostty
    brave-origin
    heliumPackage
    telegram-desktop
    signal-desktop
    session-desktop
  ];
}
