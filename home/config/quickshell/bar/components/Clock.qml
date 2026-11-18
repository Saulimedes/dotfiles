import Quickshell
import QtQuick
import ".."

Pill {
    id: pill
    active: calendar.visible
    SystemClock { id: clock; precision: SystemClock.Minutes }
    Label { text: Qt.formatDateTime(clock.date, "ddd d MMM   HH:mm") }
    onClicked: calendar.visible = !calendar.visible
    Calendar { id: calendar; anchorItem: pill }
}
