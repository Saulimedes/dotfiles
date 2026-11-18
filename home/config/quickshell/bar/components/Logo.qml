// The apple-menu spot: opens the Emacs power menu (lock, logout, suspend ...).
import QtQuick
import Quickshell
import ".."

Pill {
    Label { icon: true; text: "󱄅"; font.pixelSize: Theme.fontSize + 4 }
    onClicked: Quickshell.execDetached([Quickshell.env("HOME") + "/.local/bin/emacs-popup", "power"])
}
