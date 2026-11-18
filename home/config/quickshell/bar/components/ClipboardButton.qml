import Quickshell
import QtQuick
import ".."

Pill {
    Label { icon: true; text: "󰅌" }
    onClicked: Quickshell.execDetached([Quickshell.env("HOME") + "/.local/bin/emacs-popup", "clipboard"])
}
