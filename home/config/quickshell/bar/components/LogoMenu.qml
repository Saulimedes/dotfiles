// Start menu: search + application grid on top, Emacs entry points and theme below, session
// buttons at the bottom (elementary/Windows style). Typing searches at once; Enter starts the
// highlighted app, Esc or a click outside closes. Heavy lifting stays in Emacs (emacs-popup).
import Quickshell
import Quickshell.Wayland
import Quickshell.Widgets
import QtQuick
import ".."

PanelWindow {
    id: root
    required property Item anchorItem
    readonly property string popup: Quickshell.env("HOME") + "/.local/bin/emacs-popup"

    // [label, icon, command]
    readonly property var links: [
        ["Windows", "󰖲", [popup, "windows"]],
        ["Clipboard", "󰅌", [popup, "clipboard"]],
        ["Capture", "󰃀", [popup, "capture"]],
        ["Displays", "󰍹", [popup, "displays"]],
        ["Emacs", "", [popup, "frame"]],
        ["Files", "󰉋", [popup, "dired"]],
        ["Terminal", "", ["kitty"]],
        ["Browser", "󰖟", ["brave-origin"]]
    ]
    readonly property var session: [
        ["󰌾", "Lock", ["loginctl", "lock-session"]],
        ["󰤄", "Sleep", ["systemctl", "suspend"]],
        ["󰐥", "Log out, restart, shut down…", [popup, "power"]]
    ]

    property int sel: 0
    readonly property var apps: {
        const q = search.text.trim().toLowerCase()
        return DesktopEntries.applications.values
            .filter(e => !e.noDisplay && (q === "" || e.name.toLowerCase().includes(q)
                || (e.genericName || "").toLowerCase().includes(q)
                || (e.keywords || []).some(k => k.toLowerCase().includes(q))))
            .sort((a, b) => {
                // names starting with the query first
                const sa = q !== "" && a.name.toLowerCase().startsWith(q) ? 0 : 1
                const sb = q !== "" && b.name.toLowerCase().startsWith(q) ? 0 : 1
                return sa - sb || a.name.localeCompare(b.name)
            })
    }

    function run(cmd) { Quickshell.execDetached(cmd); visible = false }
    function launch(entry) { entry.execute(); visible = false }

    screen: anchorItem.QsWindow.window ? anchorItem.QsWindow.window.screen : null
    anchors { top: true; bottom: true; left: true; right: true }
    exclusionMode: ExclusionMode.Ignore
    color: "transparent"
    WlrLayershell.namespace: "startmenu"
    WlrLayershell.layer: WlrLayer.Overlay
    WlrLayershell.keyboardFocus: visible ? WlrKeyboardFocus.OnDemand : WlrKeyboardFocus.None
    visible: false
    onVisibleChanged: if (visible) { search.text = ""; sel = 0; search.forceActiveFocus() }

    // click anywhere outside closes
    MouseArea { anchors.fill: parent; onClicked: root.visible = false }

    Rectangle {
        id: panel
        x: 6
        y: Theme.barHeight + 4
        width: 600
        height: col.implicitHeight + 24
        radius: 12
        color: Qt.alpha(Theme.bg, 0.96)
        border { width: 1; color: Theme.barBorder }
        MouseArea { anchors.fill: parent } // swallow clicks inside the panel

        Column {
            id: col
            anchors { left: parent.left; right: parent.right; top: parent.top; margins: 12 }
            spacing: 10

            // --- search
            Rectangle {
                width: parent.width
                height: 38
                radius: 8
                color: Qt.alpha(Theme.fg, 0.08)
                border { width: 1; color: search.activeFocus ? Theme.accent : "transparent" }
                Label { icon: true; x: 12; text: "󰍉"; color: Theme.muted }
                TextInput {
                    id: search
                    anchors { fill: parent; leftMargin: 38; rightMargin: 12 }
                    verticalAlignment: TextInput.AlignVCenter
                    color: Theme.fg
                    font.family: Theme.font
                    font.pixelSize: Theme.fontSize + 1
                    selectByMouse: true
                    clip: true
                    onTextChanged: root.sel = 0
                    Keys.onEscapePressed: root.visible = false
                    Keys.onReturnPressed: if (root.apps.length) root.launch(root.apps[root.sel])
                    Keys.onRightPressed: event => { if (root.sel < root.apps.length - 1) root.sel++; else event.accepted = false }
                    Keys.onLeftPressed: event => { if (root.sel > 0) root.sel--; else event.accepted = false }
                    Keys.onDownPressed: root.sel = Math.min(root.apps.length - 1, root.sel + grid.columns)
                    Keys.onUpPressed: root.sel = Math.max(0, root.sel - grid.columns)
                    Text {
                        visible: !search.text
                        anchors.verticalCenter: parent.verticalCenter
                        text: "Search applications"
                        color: Theme.muted
                        font: search.font
                    }
                }
            }

            // --- applications
            GridView {
                id: grid
                readonly property int columns: 5
                width: parent.width
                height: 3 * cellHeight
                cellWidth: width / columns
                cellHeight: 92
                clip: true
                model: root.apps
                currentIndex: root.sel
                highlightMoveDuration: 0
                boundsBehavior: Flickable.StopAtBounds
                onCurrentIndexChanged: positionViewAtIndex(currentIndex, GridView.Contain)

                delegate: Item {
                    id: tile
                    required property var modelData
                    required property int index
                    width: grid.cellWidth
                    height: grid.cellHeight
                    Rectangle {
                        anchors { fill: parent; margins: 3 }
                        radius: 8
                        color: tile.index === root.sel ? Theme.pill : tileArea.containsMouse ? Theme.hover : "transparent"
                    }
                    Column {
                        anchors { centerIn: parent }
                        spacing: 6
                        IconImage {
                            anchors.horizontalCenter: parent.horizontalCenter
                            implicitSize: 40
                            source: Quickshell.iconPath(tile.modelData.icon, "application-x-executable")
                        }
                        Text {
                            width: tile.width - 14
                            horizontalAlignment: Text.AlignHCenter
                            elide: Text.ElideRight
                            text: tile.modelData.name
                            color: Theme.fg
                            font.family: Theme.font
                            font.pixelSize: Theme.fontSize - 2
                        }
                    }
                    MouseArea {
                        id: tileArea
                        anchors.fill: parent
                        hoverEnabled: true
                        onEntered: root.sel = tile.index
                        onClicked: root.launch(tile.modelData)
                    }
                }

                Text {
                    visible: root.apps.length === 0
                    anchors.centerIn: parent
                    text: "No applications match"
                    color: Theme.muted
                    font.family: Theme.font
                }
            }

            Rectangle { width: parent.width; height: 1; color: Theme.barBorder }

            // --- Emacs entry points and launchers
            Flow {
                width: parent.width
                spacing: 6
                Repeater {
                    model: root.links
                    Rectangle {
                        required property var modelData
                        width: chip.implicitWidth + 24
                        height: 30
                        radius: 8
                        color: chipArea.containsMouse ? Theme.accent : Qt.alpha(Theme.fg, 0.08)
                        Row {
                            id: chip
                            anchors.centerIn: parent
                            spacing: 6
                            Label { icon: true; text: modelData[1]; color: chipArea.containsMouse ? Theme.bg : Theme.fg }
                            Label { text: modelData[0]; color: chipArea.containsMouse ? Theme.bg : Theme.fg; font.pixelSize: Theme.fontSize - 1 }
                        }
                        MouseArea {
                            id: chipArea
                            anchors.fill: parent
                            hoverEnabled: true
                            onClicked: root.run(modelData[2])
                        }
                    }
                }
            }

            Rectangle { width: parent.width; height: 1; color: Theme.barBorder }

            // --- theme (left), session (right)
            Item {
                width: parent.width
                height: 32
                Row {
                    spacing: 6
                    Repeater {
                        model: [["Next theme", "󰸌", ["theme", "next"]], ["Light / dark", "󰔎", ["theme", "toggle"]]]
                        Rectangle {
                            required property var modelData
                            width: tchip.implicitWidth + 24
                            height: 30
                            radius: 8
                            color: tArea.containsMouse ? Theme.accent : Qt.alpha(Theme.fg, 0.08)
                            Row {
                                id: tchip
                                anchors.centerIn: parent
                                spacing: 6
                                Label { icon: true; text: modelData[1]; color: tArea.containsMouse ? Theme.bg : Theme.fg }
                                Label { text: modelData[0]; color: tArea.containsMouse ? Theme.bg : Theme.fg; font.pixelSize: Theme.fontSize - 1 }
                            }
                            MouseArea {
                                id: tArea
                                anchors.fill: parent
                                hoverEnabled: true
                                onClicked: root.run(modelData[2])
                            }
                        }
                    }
                }
                Row {
                    anchors.right: parent.right
                    spacing: 6
                    Repeater {
                        model: root.session
                        Rectangle {
                            required property var modelData
                            width: 34
                            height: 30
                            radius: 8
                            color: sArea.containsMouse ? (modelData[1].startsWith("Log") ? Theme.critical : Theme.accent) : Qt.alpha(Theme.fg, 0.08)
                            Label { icon: true; anchors.centerIn: parent; text: modelData[0]; color: sArea.containsMouse ? Theme.bg : Theme.fg }
                            MouseArea {
                                id: sArea
                                anchors.fill: parent
                                hoverEnabled: true
                                onClicked: root.run(modelData[2])
                            }
                        }
                    }
                }
            }
        }
    }
}
