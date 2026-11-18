import QtQuick
import ".."

Text {
    property bool icon: false
    color: Theme.fg
    font.family: icon ? Theme.iconFont : Theme.font
    font.pixelSize: icon ? Theme.fontSize + 2 : Theme.fontSize
    renderType: Text.NativeRendering
    anchors.verticalCenter: parent ? parent.verticalCenter : undefined
}
