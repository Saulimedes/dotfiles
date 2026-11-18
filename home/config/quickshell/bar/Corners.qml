// Rounded screen corners, drawn over everything (click-through).
import Quickshell
import Quickshell.Wayland
import QtQuick

Variants {
    model: Quickshell.screens

    PanelWindow {
        required property var modelData
        screen: modelData
        anchors { top: true; left: true; right: true; bottom: true }
        exclusiveZone: -1
        mask: Region {}
        color: "transparent"
        WlrLayershell.layer: WlrLayer.Overlay
        WlrLayershell.namespace: "corners"

        Repeater {
            model: [[0, 0], [1, 0], [0, 1], [1, 1]]
            Canvas {
                required property var modelData
                readonly property int r: 10
                width: r; height: r
                x: modelData[0] ? parent.width - r : 0
                y: modelData[1] ? parent.height - r : 0
                onPaint: {
                    const c = getContext("2d")
                    c.reset()
                    c.fillStyle = "black"
                    // the corner square minus the quarter circle that stays visible
                    c.beginPath()
                    c.rect(0, 0, r, r)
                    c.arc(modelData[0] ? 0 : r, modelData[1] ? 0 : r, r, 0, Math.PI * 2, true)
                    c.fill("evenodd")
                }
            }
        }
    }
}
