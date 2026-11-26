// New-window mode (script layout-mode); the icon shows it.
import Quickshell
import Quickshell.Io
import QtQuick
import ".."

Pill {
    id: toggle
    property bool floating: false
    Label { icon: true; text: toggle.floating ? "󰖲" : "󰕰" }
    onClicked: Quickshell.execDetached([Quickshell.env("HOME") + "/.local/bin/layout-mode", "toggle"])

    FileView {
        id: state
        path: Quickshell.env("XDG_RUNTIME_DIR") + "/layout-mode"
        printErrors: false
        onLoaded: toggle.floating = text().trim() === "floating"
    }
    Timer { interval: 1000; running: true; repeat: true; onTriggered: state.reload() }
}
