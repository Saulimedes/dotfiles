// Where a macOS bar has File Edit View ...: the workspaces, occupied and focused only.
import QtQuick
import QtQuick.Layouts
import ".."

Row {
    property string output: ""
    Layout.fillHeight: true
    spacing: 2
    Repeater {
        model: Niri.workspacesFor(output)
        Pill {
            required property var modelData
            height: parent.height
            active: modelData.is_focused
            Label {
                text: modelData.name ?? modelData.idx
                color: modelData.is_urgent ? Theme.critical
                     : modelData.is_focused ? Theme.fg : Theme.muted
                font.weight: modelData.is_focused ? Font.DemiBold : Font.Normal
            }
            onClicked: Niri.action("focus-workspace", String(modelData.idx))
            onWheel: w => Niri.action(w.angleDelta.y < 0 ? "focus-workspace-down" : "focus-workspace-up")
        }
    }
}
