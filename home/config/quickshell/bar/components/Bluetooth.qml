import Quickshell
import Quickshell.Bluetooth
import QtQuick
import ".."

Pill {
    readonly property var adapter: Bluetooth.defaultAdapter
    visible: adapter !== null
    Label {
        icon: true
        color: adapter && adapter.enabled ? Theme.fg : Theme.muted
        text: adapter && adapter.enabled ? "󰂯" : "󰂲"
    }
    onClicked: mouse => {
        if (mouse.button === Qt.RightButton) { if (adapter) adapter.enabled = !adapter.enabled }
        else Quickshell.execDetached(["noctalia", "msg", "panel-toggle", "control-center", "bluetooth"])
    }
}
