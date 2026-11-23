// New-window mode: floating <-> tiling (script layout-mode, state file in the runtime dir).
// Switching also flips the windows of the current workspace. The icon shows the mode.
import Quickshell
import Quickshell.Io
import QtQuick
import ".."

Pill {
    property bool floating: false
    Label { icon: true; text: floating ? "󰖲" : "󰕰" }
    onClicked: Quickshell.execDetached([Quickshell.env("HOME") + "/.local/bin/layout-mode", "toggle"])

    FileView {
        path: Quickshell.env("XDG_RUNTIME_DIR") + "/layout-mode"
        watchChanges: true
        onFileChanged: reload()
        onLoaded: parent.floating = text().trim() === "floating"
        onLoadFailed: parent.floating = false
    }
}
