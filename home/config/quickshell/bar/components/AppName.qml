import QtQuick
import ".."

Pill {
    Label { text: Niri.appName; font.weight: Font.DemiBold }
    onClicked: Niri.action("toggle-overview")
}
