import QtQuick
import ".."

Pill {
    Label { icon: true; text: "󱂬" }
    onClicked: Niri.action("toggle-overview")
}
