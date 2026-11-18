// The apple-menu spot: a menu of launchers, Emacs entry points, theme and power.
import QtQuick
import Quickshell
import ".."

Pill {
    id: pill
    active: menu.visible
    Label { icon: true; text: "󱄅"; font.pixelSize: Theme.fontSize + 4 }
    onClicked: menu.visible = !menu.visible
    LogoMenu { id: menu; anchorItem: pill }
}
