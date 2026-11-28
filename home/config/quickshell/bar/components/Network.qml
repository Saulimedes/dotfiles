import Quickshell
import Quickshell.Networking
import QtQuick
import ".."

Pill {
    readonly property var wifi: {
        for (const d of Networking.devices.values)
            if (d.networks)
                for (const n of d.networks.values) if (n.connected) return n
        return null
    }
    Label {
        icon: true
        color: wifi ? Theme.fg : Theme.muted
        text: !wifi ? "󰤮" : wifi.signalStrength > 0.75 ? "󰤨" : wifi.signalStrength > 0.5 ? "󰤥" : wifi.signalStrength > 0.25 ? "󰤢" : "󰤟"
    }
    onClicked: mouse => Quickshell.execDetached(mouse.button === Qt.RightButton ? ["nm-connection-editor"] : ["noctalia", "msg", "panel-toggle", "control-center", "network"])
}
