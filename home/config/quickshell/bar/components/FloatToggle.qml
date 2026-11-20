// Tiled <-> floating for the focused window; the icon shows what it is now.
import QtQuick
import ".."

Pill {
    readonly property bool floating: Niri.focused ? Niri.focused.is_floating : false
    Label { icon: true; text: floating ? "󰖲" : "󰕰" }
    onClicked: Niri.action("toggle-window-floating")
}
