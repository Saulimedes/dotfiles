import Quickshell
import QtQuick
import ".."

Pill {
    Label { icon: true; text: "󰒓" }
    onClicked: Quickshell.execDetached(["noctalia", "msg", "panel-toggle", "control-center"])
}
