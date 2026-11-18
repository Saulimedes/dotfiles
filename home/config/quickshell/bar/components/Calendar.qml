// Month view under the clock, optionally with ISO week numbers (the "KW" toggle,
// remembered in Settings). Closes shortly after the pointer leaves it.
import Quickshell
import QtQuick
import ".."

PopupWindow {
    id: root
    required property Item anchorItem
    property date today: new Date()
    property int year: today.getFullYear()
    property int month: today.getMonth()
    readonly property bool weeks: Settings.weekNumbers
    readonly property int cols: weeks ? 8 : 7

    anchor.item: anchorItem
    anchor.edges: Edges.Bottom | Edges.Right
    anchor.gravity: Edges.Bottom | Edges.Left
    anchor.margins.top: 4
    implicitWidth: weeks ? 292 : 260
    implicitHeight: col.implicitHeight + 24
    color: "transparent"

    // ISO 8601 week number
    function isoWeek(d) {
        const t = new Date(Date.UTC(d.getFullYear(), d.getMonth(), d.getDate()))
        t.setUTCDate(t.getUTCDate() + 4 - (t.getUTCDay() || 7))
        const y0 = new Date(Date.UTC(t.getUTCFullYear(), 0, 1))
        return Math.ceil(((t - y0) / 86400000 + 1) / 7)
    }
    function shift(d) {
        const n = new Date(year, month + d, 1)
        year = n.getFullYear(); month = n.getMonth()
    }
    onVisibleChanged: if (visible) { today = new Date(); year = today.getFullYear(); month = today.getMonth() }

    Timer { id: leave; interval: 1500; onTriggered: root.visible = false }

    Rectangle {
        anchors.fill: parent
        radius: 10
        color: Qt.alpha(Theme.bg, 0.94)
        border { width: 1; color: Theme.barBorder }

        HoverHandler { onHoveredChanged: hovered ? leave.stop() : leave.restart() }

        Column {
            id: col
            anchors { fill: parent; margins: 12 }
            spacing: 8

            Item {
                width: parent.width; height: 24
                Label {
                    anchors.verticalCenter: parent.verticalCenter
                    text: Qt.formatDate(new Date(root.year, root.month, 1), "MMMM yyyy")
                    font.weight: Font.DemiBold
                }
                Row {
                    anchors { right: parent.right; verticalCenter: parent.verticalCenter }
                    spacing: 2
                    Rectangle { // calendar week toggle
                        width: kw.implicitWidth + 12; height: 24; radius: 6
                        color: root.weeks ? Theme.pill : kwArea.containsMouse ? Theme.hover : "transparent"
                        Label {
                            id: kw
                            anchors.centerIn: parent
                            text: "KW"
                            color: root.weeks ? Theme.fg : Theme.muted
                            font.pixelSize: Theme.fontSize - 2
                        }
                        MouseArea {
                            id: kwArea
                            anchors.fill: parent
                            hoverEnabled: true
                            onClicked: { Settings.weekNumbers = !Settings.weekNumbers; Settings.save() }
                        }
                    }
                    Repeater {
                        model: [["󰅁", -1], ["󰅂", 1]]
                        Rectangle {
                            required property var modelData
                            width: 24; height: 24; radius: 6
                            color: nav.containsMouse ? Theme.hover : "transparent"
                            Label { anchors.centerIn: parent; icon: true; text: modelData[0] }
                            MouseArea {
                                id: nav
                                anchors.fill: parent
                                hoverEnabled: true
                                onClicked: root.shift(modelData[1])
                            }
                        }
                    }
                }
            }

            Grid {
                columns: root.cols
                width: parent.width
                // header row: a blank over the week column, then Mo..Su
                Repeater {
                    model: root.weeks ? ["", "Mo", "Tu", "We", "Th", "Fr", "Sa", "Su"]
                                      : ["Mo", "Tu", "We", "Th", "Fr", "Sa", "Su"]
                    Item {
                        required property string modelData
                        width: col.width / root.cols
                        height: 20
                        Label {
                            anchors.centerIn: parent
                            text: parent.modelData
                            color: Theme.muted
                            font.pixelSize: Theme.fontSize - 2
                        }
                    }
                }
                // six weeks; with weeks on, each row starts with its week number
                Repeater {
                    model: 6 * root.cols
                    Item {
                        required property int index
                        readonly property int row: Math.floor(index / root.cols)
                        readonly property int dayCol: index % root.cols - (root.weeks ? 1 : 0)
                        readonly property bool isWeek: dayCol < 0
                        readonly property var first: new Date(root.year, root.month, 1)
                        readonly property var date: new Date(root.year, root.month,
                            row * 7 + Math.max(dayCol, 0) - (first.getDay() + 6) % 7 + 1)
                        readonly property bool isToday: !isWeek && date.toDateString() === root.today.toDateString()
                        width: col.width / root.cols
                        height: 28
                        Rectangle {
                            anchors.centerIn: parent
                            width: 26; height: 26; radius: 13
                            color: isToday ? Theme.accent : "transparent"
                        }
                        Label {
                            anchors.centerIn: parent
                            text: isWeek ? root.isoWeek(date) : date.getDate()
                            color: isWeek ? Theme.muted
                                 : isToday ? Theme.bg
                                 : date.getMonth() === root.month ? Theme.fg : Theme.muted
                            font.pixelSize: isWeek ? Theme.fontSize - 2 : Theme.fontSize
                            font.weight: isToday ? Font.DemiBold : Font.Normal
                        }
                    }
                }
            }
        }
    }
}
