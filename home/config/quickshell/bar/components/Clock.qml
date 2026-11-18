import Quickshell
import QtQuick
import ".."

Pill {
    SystemClock { id: clock; precision: SystemClock.Minutes }
    Label { text: Qt.formatDateTime(clock.date, "ddd d MMM   HH:mm") }
}
