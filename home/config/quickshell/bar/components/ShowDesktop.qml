// niri's overview: every workspace zoomed out over the wallpaper, scroll through them, click again to leave.
import QtQuick
import ".."

Pill {
    Label { icon: true; text: "󰕮" }
    onClicked: Niri.action("toggle-overview")
}
