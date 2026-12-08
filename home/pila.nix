{ pkgs, ... }:
let
  spawn = c: "spawn ${c}";
  lock = "spawn noctalia msg status >/dev/null 2>&1 || noctalia -d; i=0; until noctalia msg session lock || [ $i -ge 50 ]; do sleep 0.2; i=$((i + 1)); done";
in
{
  xdg.configFile."pila/config.toml".source = (pkgs.formats.toml { }).generate "pila.toml" {
    mod = "alt";
    terminal = "kitty";
    launcher = "noctalia msg panel-toggle launcher";
    autostart = [ "theme apply >/dev/null 2>&1" ];
    gaps = 6;
    keyboard = {
      layout = "us-semi,us-de";
      options = "ctrl:nocaps,grp:shifts_toggle";
      repeat-delay = 250;
      repeat-rate = 40;
    };
    input.touchpad = {
      tap = true;
      disable-while-typing = true;
    };
    bindings = {
      Mod = "none";
      "Mod+L" = "none";
      "Super+space" = "launcher";
      "Super+Return" = "terminal";
      "Super+Shift+Return" = spawn "sh -c '~/.local/bin/emacs-popup vterm'";
      "Super+e" = spawn "sh -c '~/.local/bin/emacs-popup frame'";
      "Super+Shift+e" = spawn "sh -c '~/.local/bin/emacs-popup dired'";
      "Super+b" = spawn "brave-origin";
      "Super+n" = spawn "psysonic";
      "Super+s" = spawn "noctalia msg panel-toggle control-center";
      "Super+Shift+w" = spawn "noctalia msg panel-toggle wallpaper";
      "Super+v" = spawn "noctalia msg panel-toggle clipboard";
      "Super+Escape" = lock;
      "Super+Shift+t" = spawn "theme next";
      "Super+Alt+t" = spawn "theme toggle";
      "Super+q" = "close";
      "Super+f" = "fullscreen";
      "Super+Shift+k" = "maximize";
      "Super+Shift+h" = "snap left";
      "Super+Shift+l" = "snap right";
      "Alt+Tab" = spawn "noctalia msg window-switcher hold all";
      "Alt+Shift+Tab" = spawn "noctalia msg window-switcher hold all reverse";
      "Alt+grave" = spawn "noctalia msg window-switcher hold current";
      "Alt+Shift+grave" = spawn "noctalia msg window-switcher hold current reverse";
      "Super+Shift+s" = spawn "noctalia msg screenshot-region";
      "Super+comma" = spawn "noctalia msg settings-toggle";
      XF86AudioRaiseVolume = { action = spawn "noctalia msg volume-up"; repeat = true; };
      XF86AudioLowerVolume = { action = spawn "noctalia msg volume-down"; repeat = true; };
      XF86AudioMute = spawn "noctalia msg volume-mute";
      XF86MonBrightnessUp = { action = spawn "noctalia msg brightness-up"; repeat = true; };
      XF86MonBrightnessDown = { action = spawn "noctalia msg brightness-down"; repeat = true; };
    };
    layer-rule = [
      { namespace = "noctalia-*"; animations = false; }
    ];
    window-rule = [
      { app-id = "dev.noctalia.Noctalia"; title-bar = true; }
    ];
    permission = [
      { executable = "/nix/store/*/bin/noctalia"; access = "allow"; }
    ];
  };
}
