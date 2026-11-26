// A bar item: padding, hover highlight, optional click.
import QtQuick
import QtQuick.Layouts
import ".."

Item {
    id: root
    default property alias content: row.data
    property bool active: false
    readonly property alias hovered: area.containsMouse
    signal clicked(var mouse)
    signal wheel(var wheel)

    Layout.fillHeight: true
    implicitWidth: row.implicitWidth + 16

    Rectangle {
        anchors { fill: parent; topMargin: 3; bottomMargin: 3 }
        radius: 6
        color: root.active ? Theme.pill : area.containsMouse ? Theme.hover : "transparent"
    }
    Row {
        id: row
        anchors.centerIn: parent
        spacing: 6
    }
    MouseArea {
        id: area
        anchors.fill: parent
        hoverEnabled: true
        acceptedButtons: Qt.LeftButton | Qt.RightButton
        onClicked: mouse => root.clicked(mouse)
        onWheel: w => root.wheel(w)
    }
}
