import Quickshell.Services.SystemTray
import QtQuick
import ".."

Row {
    spacing: 4
    Repeater {
        model: SystemTray.items
        Pill {
            required property var modelData
            height: parent.height
            Image {
                width: 16; height: 16
                source: modelData.icon
                anchors.verticalCenter: parent.verticalCenter
            }
            onClicked: mouse => mouse.button === Qt.LeftButton
                ? modelData.activate()
                : modelData.display(QsWindow.window, 0, Theme.barHeight)
        }
    }
}
