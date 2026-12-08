{ lib, ... }:
let
  cmd = c: "sh -c '${c}'";
  commands = {
    launcher = [ "<super> KEY_SPACE" "noctalia msg panel-toggle launcher" ];
    control = [ "<super> KEY_S" "noctalia msg panel-toggle control-center" ];
    wallpaper = [ "<super> <shift> KEY_W" "noctalia msg panel-toggle wallpaper" ];
    clipboard = [ "<super> KEY_V" "noctalia msg panel-toggle clipboard" ];
    term = [ "<super> KEY_ENTER" "kitty" ];
    vterm = [ "<super> <shift> KEY_ENTER" (cmd "~/.local/bin/emacs-popup vterm") ];
    emacs = [ "<super> KEY_E" (cmd "~/.local/bin/emacs-popup frame") ];
    dired = [ "<super> <shift> KEY_E" (cmd "~/.local/bin/emacs-popup dired") ];
    browser = [ "<super> KEY_B" "brave-origin" ];
    music = [ "<super> KEY_N" "psysonic" ];
    switch = [ "<alt> KEY_TAB" "noctalia msg window-switcher hold all" ];
    switchback = [ "<alt> <shift> KEY_TAB" "noctalia msg window-switcher hold all reverse" ];
    app = [ "<alt> KEY_GRAVE" "noctalia msg window-switcher hold current" ];
    appback = [ "<alt> <shift> KEY_GRAVE" "noctalia msg window-switcher hold current reverse" ];
    lock = [ "<super> KEY_ESC" "loginctl lock-session" ];
    themenext = [ "<super> <shift> KEY_T" "theme next" ];
    themetoggle = [ "<super> <alt> KEY_T" "theme toggle" ];
  };
in
{
  xdg.configFile."wayfire.ini".text = lib.generators.toINI { } {
    core = {
      plugins = "autostart command window-rules place move resize grid wobbly animate decoration foreign-toplevel wm-actions switcher vswitch session-lock idle ipc ipc-rules xdg-activation shortcuts-inhibit gtk-shell wayfire-shell";
      vwidth = 4;
      vheight = 1;
      close_top_view = "<super> KEY_Q";
      preferred_decoration_mode = "server";
    };
    input = {
      xkb_layout = "us-semi,us-de";
      xkb_options = "ctrl:nocaps,grp:shifts_toggle";
      kb_repeat_rate = 40;
      kb_repeat_delay = 250;
      tap_to_click = true;
      disable_touchpad_while_typing = true;
    };
    move.activate = "<alt> BTN_LEFT";
    resize.activate = "<alt> BTN_RIGHT";
    wobbly = {
      friction = 3;
      spring_k = 8;
    };
    decoration = {
      title_height = 0;
      border_size = 3;
    };
    place.mode = "cascade";
    switcher = {
      next_view = "<super> KEY_TAB";
      prev_view = "<super> <shift> KEY_TAB";
    };
    grid = {
      slot_l = "<super> <shift> KEY_H";
      slot_r = "<super> <shift> KEY_L";
      slot_c = "<super> KEY_M";
    };
    wm-actions = {
      toggle_fullscreen = "<super> KEY_F";
      toggle_maximize = "<super> <shift> KEY_K";
      minimize = "<super> KEY_DOWN";
    };
    vswitch = {
      binding_left = "<super> <ctrl> KEY_LEFT";
      binding_right = "<super> <ctrl> KEY_RIGHT";
      with_win_left = "<super> <ctrl> <shift> KEY_LEFT";
      with_win_right = "<super> <ctrl> <shift> KEY_RIGHT";
    };
    command =
      lib.mapAttrs' (n: v: lib.nameValuePair "binding_${n}" (builtins.elemAt v 0)) commands
      // lib.mapAttrs' (n: v: lib.nameValuePair "command_${n}" (builtins.elemAt v 1)) commands;
    autostart = {
      session = "dbus-update-activation-environment --systemd WAYLAND_DISPLAY DISPLAY XDG_CURRENT_DESKTOP XCURSOR_THEME XCURSOR_SIZE; systemctl --user reset-failed; systemctl --user start wayfire-session.target";
      autostart_wf_shell = false;
      scale = "~/.local/bin/wlr-autoscale";
      theme = "theme apply >/dev/null 2>&1";
    };
  };

  systemd.user.targets.wayfire-session.Unit = {
    Description = "wayfire session";
    BindsTo = [ "graphical-session.target" ];
    Wants = [ "graphical-session-pre.target" ];
    After = [ "graphical-session-pre.target" ];
  };
}
