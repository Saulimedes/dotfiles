import Quickshell
import QtQuick
import ".."

Pill {
    id: pill
    active: calendar.visible
    SystemClock { id: clock; precision: SystemClock.Minutes }
    Label { text: Qt.formatDateTime(clock.date, "ddd d MMM   HH:mm") }
    onClicked: mouse => {
        if (mouse.button === Qt.RightButton) calendar.visible = !calendar.visible
        else Quickshell.execDetached(["noctalia", "msg", "panel-toggle", "control-center", "calendar"])
    }
    Calendar { id: calendar; anchorItem: pill }
}
