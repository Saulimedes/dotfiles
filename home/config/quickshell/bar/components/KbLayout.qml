import QtQuick
import ".."

Pill {
    Label { text: Niri.layout.toUpperCase(); color: Theme.muted; font.pixelSize: Theme.fontSize - 2 }
    onClicked: Niri.action("switch-layout", "next")
}
