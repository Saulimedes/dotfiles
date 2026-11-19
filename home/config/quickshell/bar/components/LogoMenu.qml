// The apple-menu: launchers, Emacs entry points, theme and power. Closes shortly after
// the pointer leaves it. Heavy lifting stays in Emacs (emacs-popup).
import Quickshell
import QtQuick
import ".."

PopupWindow {
    id: root
    required property Item anchorItem
    readonly property string popup: Quickshell.env("HOME") + "/.local/bin/emacs-popup"

    // [label, command, shortcut hint]; a lone "-" is a separator
    readonly property var entries: [
        ["Applications…", [popup, "launcher"], "Super Space"],
        ["Windows…", [popup, "windows"], "Super Tab"],
        ["Clipboard History…", [popup, "clipboard"], "Super V"],
        ["Quick Capture", [popup, "capture"], "Super C"],
        ["Displays…", [popup, "displays"], "Super P"],
        "-",
        ["Terminal", ["kitty"], "Super Return"],
        ["Browser", ["brave-origin"], "Super B"],
        ["Emacs", [popup, "frame"], "Super E"],
        ["Files", [popup, "dired"], "Super ⇧E"],
        "-",
        ["Next Theme", ["theme", "next"], "Super ⇧T"],
        ["Light / Dark", ["theme", "toggle"], "Super Alt T"],
        "-",
        ["Lock Screen", ["loginctl", "lock-session"], "Super Esc"],
        ["Sleep", ["systemctl", "suspend"], ""],
        ["Log Out, Restart, Shut Down…", [popup, "power"], "Super ⇧Esc"]
    ]

    anchor.item: anchorItem
    anchor.edges: Edges.Bottom | Edges.Left
    anchor.gravity: Edges.Bottom | Edges.Right
    anchor.margins.top: 4
    implicitWidth: 320
    implicitHeight: menu.implicitHeight + 16
    color: "transparent"

    Timer { id: leave; interval: 1500; onTriggered: root.visible = false }

    Rectangle {
        anchors.fill: parent
        radius: 10
        color: Qt.alpha(Theme.bg, 0.94)
        border { width: 1; color: Theme.barBorder }
        HoverHandler { onHoveredChanged: hovered ? leave.stop() : leave.restart() }

        Column {
            id: menu
            anchors { fill: parent; margins: 8 }
            Repeater {
                model: root.entries
                Item {
                    required property var modelData
                    readonly property bool sep: modelData === "-"
                    width: menu.width
                    height: sep ? 9 : 28

                    Rectangle {
                        visible: parent.sep
                        anchors { verticalCenter: parent.verticalCenter; left: parent.left; right: parent.right; margins: 6 }
                        height: 1
                        color: Theme.barBorder
                    }
                    Rectangle {
                        visible: !parent.sep
                        anchors.fill: parent
                        radius: 6
                        color: area.containsMouse ? Theme.accent : "transparent"
                        Label {
                            x: 10
                            text: parent.parent.sep ? "" : parent.parent.modelData[0]
                            color: area.containsMouse ? Theme.bg : Theme.fg
                        }
                        Label {
                            anchors.right: parent.right
                            anchors.rightMargin: 10
                            text: parent.parent.sep ? "" : parent.parent.modelData[2]
                            color: area.containsMouse ? Theme.bg : Theme.muted
                            font.pixelSize: Theme.fontSize - 2
                        }
                        MouseArea {
                            id: area
                            anchors.fill: parent
                            hoverEnabled: true
                            onClicked: {
                                Quickshell.execDetached(parent.parent.modelData[1])
                                root.visible = false
                            }
                        }
                    }
                }
            }
        }
    }
}
