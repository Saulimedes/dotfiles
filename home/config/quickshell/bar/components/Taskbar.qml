// Open windows grouped by app; hovering a group lists its windows.
import Quickshell
import Quickshell.Io
import Quickshell.Widgets
import QtQuick
import ".."

Item {
    id: bar
    property string output: ""
    property real maxWidth: 0
    readonly property var tasks: Niri.tasksFor(output)
    property string menuApp: ""
    property Item menuAnchor: null
    property string hoverApp: ""
    property Item hoverItem: null
    property var buffers: []
    height: parent.height
    width: Math.min(row.implicitWidth, maxWidth)
    clip: true

    function windowsOf(app) { return tasks.filter(w => (w.app_id || "") === app) }
    function iconOf(app) {
        const e = DesktopEntries.heuristicLookup(app)
        return Quickshell.iconPath(e ? e.icon : app, "application-x-executable")
    }
    function jump(w) { Niri.action("focus-window", "--id", String(w.id)) }
    function cycle(app, step) {
        const list = windowsOf(app)
        const i = list.findIndex(w => w.is_focused)
        if (i >= 0) return jump(list[(i + step + list.length) % list.length])
        const t = w => w.focus_timestamp ? w.focus_timestamp.secs + w.focus_timestamp.nanos / 1e9 : 0
        jump(list.slice().sort((a, b) => t(b) - t(a))[0])
    }
    function showMenu(app, item) {
        if (menu.visible && menuApp === app) return
        menu.visible = false
        menuApp = app
        menuAnchor = item
        menu.visible = true
        if (app === "emacs") query.running = true
    }

    Timer { id: enter; interval: 250; onTriggered: if (bar.hoverItem) bar.showMenu(bar.hoverApp, bar.hoverItem) }
    Timer { id: leave; interval: 300; onTriggered: if (!menuHover.hovered) menu.visible = false }

    Row {
        id: row
        anchors.verticalCenter: parent.verticalCenter
        height: parent.height
        spacing: 2
        Repeater {
            model: ScriptModel { values: [...new Set(bar.tasks.map(w => w.app_id || ""))] }
            Pill {
                id: group
                required property string modelData
                readonly property var windows: bar.windowsOf(modelData)
                readonly property var current: windows.find(w => w.is_focused) || null
                height: parent.height
                active: current !== null
                opacity: windows.some(w => Niri.activeOn(bar.output, w.workspace_id)) ? 1 : 0.5

                IconImage {
                    implicitSize: 18
                    anchors.verticalCenter: parent.verticalCenter
                    source: bar.iconOf(group.modelData)
                }
                Rectangle {
                    visible: group.windows.length > 1
                    anchors.verticalCenter: parent.verticalCenter
                    width: Math.max(16, count.implicitWidth + 8); height: 16; radius: 8
                    color: Theme.hover
                    Label { id: count; anchors.centerIn: parent; text: group.windows.length; font.pixelSize: Theme.fontSize - 3 }
                }
                Label {
                    visible: group.current !== null
                    width: Math.min(implicitWidth, 220)
                    elide: Text.ElideRight
                    text: group.current ? group.current.title || "" : ""
                }
                onHoveredChanged: {
                    if (hovered) {
                        leave.stop()
                        bar.hoverApp = modelData
                        bar.hoverItem = group
                        if (menu.visible) bar.showMenu(modelData, group)
                        else enter.restart()
                    } else {
                        enter.stop()
                        leave.restart()
                    }
                }
                onClicked: mouse => {
                    if (mouse.button !== Qt.RightButton) bar.cycle(modelData, 1)
                    else if (windows.length === 1) Niri.action("close-window", "--id", String(windows[0].id))
                    else bar.showMenu(modelData, group)
                }
                onWheel: w => bar.cycle(modelData, w.angleDelta.y > 0 ? -1 : 1)
            }
        }
    }

    Process {
        id: query
        command: ["timeout", "1", "emacsclient", "--eval", "(my/niri-buffers)"]
        stdout: StdioCollector { onStreamFinished: { try { bar.buffers = JSON.parse(JSON.parse(text)) } catch (e) { bar.buffers = [] } } }
    }

    PopupWindow {
        id: menu
        readonly property var windows: bar.windowsOf(bar.menuApp)
        onWindowsChanged: if (windows.length === 0) visible = false
        anchor.item: bar.menuAnchor
        anchor.edges: Edges.Bottom
        anchor.gravity: Edges.Bottom
        anchor.margins.top: 4
        implicitWidth: 340
        implicitHeight: Math.max(1, list.implicitHeight + 12)
        color: "transparent"

        Rectangle {
            anchors.fill: parent
            radius: 10
            color: Qt.alpha(Theme.bg, 0.94)
            border { width: 1; color: Theme.barBorder }

            HoverHandler { id: menuHover; onHoveredChanged: hovered ? leave.stop() : leave.restart() }

            Column {
                id: list
                anchors { left: parent.left; right: parent.right; top: parent.top; margins: 6 }
                Repeater {
                    model: ScriptModel { values: menu.windows.map(w => w.id) }
                    Rectangle {
                        id: entry
                        required property int modelData
                        readonly property var win: menu.windows.find(w => w.id === modelData) || ({})
                        readonly property var space: Niri.workspaces.find(s => s.id === win.workspace_id)
                        width: list.width; height: 30; radius: 6
                        color: win.is_focused ? Theme.pill : over.hovered ? Theme.hover : "transparent"
                        HoverHandler { id: over }
                        MouseArea {
                            anchors.fill: parent
                            onClicked: { bar.jump(entry.win); menu.visible = false }
                        }
                        Label {
                            x: 8
                            text: entry.space ? entry.space.idx : ""
                            color: Theme.muted
                        }
                        Label {
                            x: 28; width: parent.width - 58
                            elide: Text.ElideRight
                            text: entry.win.title || bar.menuApp
                        }
                        Label {
                            x: parent.width - 22
                            icon: true
                            text: "󰅖"
                            visible: over.hovered
                            MouseArea {
                                anchors { fill: parent; margins: -6 }
                                onClicked: Niri.action("close-window", "--id", String(entry.modelData))
                            }
                        }
                    }
                }
                Label {
                    visible: bufferList.count > 0
                    anchors.verticalCenter: undefined
                    leftPadding: 8; topPadding: 6; bottomPadding: 2
                    text: "Buffers"
                    color: Theme.muted
                    font.pixelSize: Theme.fontSize - 3
                }
                Repeater {
                    id: bufferList
                    model: ScriptModel { values: bar.menuApp === "emacs" ? bar.buffers.map(b => b.name) : [] }
                    Rectangle {
                        id: item
                        required property string modelData
                        readonly property var buffer: bar.buffers.find(b => b.name === modelData) || ({})
                        width: list.width; height: 26; radius: 6
                        color: pointer.containsMouse ? Theme.hover : "transparent"
                        Label {
                            x: 8
                            icon: true
                            text: item.buffer.modified ? "󰏫" : item.buffer.shown ? "󰈈" : ""
                            color: Theme.muted
                            font.pixelSize: Theme.fontSize - 2
                        }
                        Label {
                            x: 28; width: parent.width - 36
                            elide: Text.ElideMiddle
                            text: item.modelData
                        }
                        MouseArea {
                            id: pointer
                            anchors.fill: parent
                            hoverEnabled: true
                            onClicked: {
                                Quickshell.execDetached([Quickshell.env("HOME") + "/.local/bin/emacs-jump", item.modelData])
                                menu.visible = false
                            }
                        }
                    }
                }
            }
        }
    }
}
