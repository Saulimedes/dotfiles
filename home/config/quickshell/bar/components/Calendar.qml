// Month view under the clock. Closes shortly after the pointer leaves it.
import Quickshell
import QtQuick
import ".."

PopupWindow {
    id: root
    required property Item anchorItem
    property date today: new Date()
    property int year: today.getFullYear()
    property int month: today.getMonth()

    anchor.item: anchorItem
    anchor.edges: Edges.Bottom | Edges.Right
    anchor.gravity: Edges.Bottom | Edges.Left
    anchor.margins.top: 4
    implicitWidth: 260
    implicitHeight: col.implicitHeight + 24
    color: "transparent"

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
                columns: 7
                width: parent.width
                Repeater {
                    model: ["Mo", "Tu", "We", "Th", "Fr", "Sa", "Su"]
                    Item {
                        required property string modelData
                        width: col.width / 7
                        height: 20
                        Label {
                            anchors.centerIn: parent
                            text: parent.modelData
                            color: Theme.muted
                            font.pixelSize: Theme.fontSize - 2
                        }
                    }
                }
                Repeater {
                    model: 42
                    Item {
                        required property int index
                        readonly property var first: new Date(root.year, root.month, 1)
                        readonly property var date: new Date(root.year, root.month, index - (first.getDay() + 6) % 7 + 1)
                        readonly property bool isToday: date.toDateString() === root.today.toDateString()
                        width: col.width / 7
                        height: 28
                        Rectangle {
                            anchors.centerIn: parent
                            width: 26; height: 26; radius: 13
                            color: isToday ? Theme.accent : "transparent"
                        }
                        Label {
                            anchors.centerIn: parent
                            text: date.getDate()
                            color: isToday ? Theme.bg
                                 : date.getMonth() === root.month ? Theme.fg : Theme.muted
                            font.weight: isToday ? Font.DemiBold : Font.Normal
                        }
                    }
                }
            }
        }
    }
}
