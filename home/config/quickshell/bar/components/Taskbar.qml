// Open windows: click focuses, right-click closes. The focused one shows its title,
// the rest are icons; windows on other workspaces are dimmed.
import Quickshell
import Quickshell.Widgets
import QtQuick
import QtQuick.Layouts
import ".."

Item {
    property string output: ""
    property real maxWidth: 0
    height: parent.height
    width: Math.min(row.implicitWidth, maxWidth)
    clip: true

    Row {
        id: row
        anchors.verticalCenter: parent.verticalCenter
        height: parent.height
        spacing: 2
        Repeater {
            model: Niri.tasksFor(output)
            Pill {
                required property var modelData
                readonly property var entry: DesktopEntries.heuristicLookup(modelData.app_id || "")
                height: parent.height
                active: modelData.is_focused
                opacity: Niri.activeOn(output, modelData.workspace_id) ? 1 : 0.5

                IconImage {
                    implicitSize: 18
                    anchors.verticalCenter: parent.verticalCenter
                    source: Quickshell.iconPath(entry ? entry.icon : (modelData.app_id || ""), "application-x-executable")
                }
                Label {
                    visible: modelData.is_focused
                    width: Math.min(implicitWidth, 220)
                    elide: Text.ElideRight
                    text: modelData.title || ""
                }
                onClicked: mouse => mouse.button === Qt.RightButton
                    ? Niri.action("close-window", "--id", String(modelData.id))
                    : Niri.action("focus-window", "--id", String(modelData.id))
            }
        }
    }
}
