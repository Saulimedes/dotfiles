import Quickshell
import Quickshell.Services.UPower
import QtQuick
import ".."

Pill {
    readonly property var bat: UPower.displayDevice
    readonly property bool charging: bat && (bat.state === UPowerDeviceState.Charging || bat.state === UPowerDeviceState.FullyCharged)
    visible: bat && bat.isLaptopBattery
    onClicked: Quickshell.execDetached(["noctalia", "msg", "panel-toggle", "control-center", "power"])
    Label {
        text: bat ? Math.round(bat.percentage * 100) + "%" : ""
        color: bat && bat.percentage < 0.15 && !charging ? Theme.critical : Theme.fg
    }
    Label {
        icon: true
        color: bat && bat.percentage < 0.15 && !charging ? Theme.critical
             : bat && bat.percentage < 0.3 && !charging ? Theme.warning : Theme.fg
        text: charging ? "󰂄" : !bat ? "" : bat.percentage > 0.9 ? "󰁹" : bat.percentage > 0.7 ? "󰂁" : bat.percentage > 0.5 ? "󰁿" : bat.percentage > 0.3 ? "󰁽" : "󰁻"
    }
}
