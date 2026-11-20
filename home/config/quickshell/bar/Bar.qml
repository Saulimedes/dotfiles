import Quickshell
import Quickshell.Wayland
import QtQuick
import QtQuick.Layouts
import "components"

Variants {
    model: Quickshell.screens

    PanelWindow {
        required property var modelData
        screen: modelData
        anchors { top: true; left: true; right: true }
        implicitHeight: Theme.barHeight + 12 // bar + shadow
        exclusiveZone: Theme.barHeight
        color: "transparent"
        WlrLayershell.namespace: "bar"
        mask: Region { item: background }

        Rectangle { // soft shadow under the bar
            anchors { left: parent.left; right: parent.right; top: parent.top; topMargin: Theme.barHeight }
            height: 12
            gradient: Gradient {
                GradientStop { position: 0; color: Qt.rgba(0, 0, 0, 0.18) }
                GradientStop { position: 1; color: Qt.rgba(0, 0, 0, 0) }
            }
        }

        Rectangle {
            id: background
            anchors { left: parent.left; right: parent.right; top: parent.top }
            height: Theme.barHeight
            color: Theme.barBg

            Rectangle {
                anchors { left: parent.left; right: parent.right; bottom: parent.bottom }
                height: 1
                color: Theme.barBorder
            }

            // left: logo, app name, workspaces. right: status. middle: window icons, centered on
            // the screen and limited to the space the two sides leave free
            RowLayout {
                id: leftRow
                anchors { left: parent.left; top: parent.top; bottom: parent.bottom; leftMargin: 4; bottomMargin: 1 }
                spacing: 0

                Logo {}
                AppName {}
                Workspaces { output: modelData.name }
            }

            Taskbar {
                output: modelData.name
                anchors { horizontalCenter: parent.horizontalCenter; top: parent.top; bottomMargin: 1 }
                maxWidth: parent.width - 2 * (Math.max(leftRow.width, rightRow.width) + 16)
            }

            RowLayout {
                id: rightRow
                anchors { right: parent.right; top: parent.top; bottom: parent.bottom; rightMargin: 4; bottomMargin: 1 }
                spacing: 0

                Tray {}
                KbLayout {}
                ClipboardButton {}
                Volume {}
                Bluetooth {}
                Network {}
                Battery {}
                Clock {}
                FloatToggle {}
                ShowDesktop {}
            }
        }
    }
}
