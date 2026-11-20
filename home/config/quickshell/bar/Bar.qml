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

            RowLayout {
                anchors { fill: parent; leftMargin: 4; rightMargin: 4; bottomMargin: 1 }
                spacing: 0

                Logo {}
                AppName {}
                Taskbar { output: modelData.name }

                Workspaces { output: modelData.name }
                Tray {}
                KbLayout {}
                ClipboardButton {}
                Volume {}
                Bluetooth {}
                Network {}
                Battery {}
                Clock {}
                ShowDesktop {}
            }
        }
    }
}
