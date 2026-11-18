// Top bar for niri. Workspaces: only occupied ones and the focused one, so the nine
// persistent workspaces don't fill the bar. Colors: ~/.config/theme/quickshell.json,
// rewritten by `theme`, applied live.
import Quickshell
import Quickshell.Io
import Quickshell.Wayland
import Quickshell.Services.UPower
import Quickshell.Services.Pipewire
import Quickshell.Services.SystemTray
import QtQuick
import QtQuick.Layouts

ShellRoot {
    id: root

    property var workspaces: []
    property var windows: []
    property string layoutName: ""
    property var c: ({ bg: "#1a1b26", fg: "#c0caf5", muted: "#565f89", accent: "#7aa2f7",
                       warning: "#e0af68", critical: "#f7768e" })

    FileView {
        path: Quickshell.env("HOME") + "/.config/theme/quickshell.json"
        watchChanges: true
        onFileChanged: reload()
        onLoaded: { try { root.c = JSON.parse(text()) } catch (e) { } }
    }

    // niri IPC: any event refetches the two small lists (cheap, and always consistent)
    Process {
        id: wsProc
        command: ["niri", "msg", "--json", "workspaces"]
        stdout: StdioCollector {
            onStreamFinished: { try { root.workspaces = JSON.parse(text) } catch (e) { } }
        }
    }
    Process {
        id: winProc
        command: ["niri", "msg", "--json", "windows"]
        stdout: StdioCollector {
            onStreamFinished: { try { root.windows = JSON.parse(text) } catch (e) { } }
        }
    }
    Process {
        id: kbProc
        command: ["niri", "msg", "--json", "keyboard-layouts"]
        stdout: StdioCollector {
            onStreamFinished: {
                try {
                    const k = JSON.parse(text)
                    root.layoutName = ["us", "de"][k.current_idx] // layouts from niri config.kdl
                } catch (e) { }
            }
        }
    }
    function refresh() {
        wsProc.running = true
        winProc.running = true
        kbProc.running = true
    }
    Timer { id: debounce; interval: 30; onTriggered: root.refresh() }
    Process {
        id: evProc
        running: true
        command: ["niri", "msg", "--json", "event-stream"]
        stdout: SplitParser { onRead: debounce.restart() }
        onExited: restart.start()
    }
    Timer { id: restart; interval: 1000; onTriggered: evProc.running = true }
    Component.onCompleted: refresh()

    readonly property var visibleWorkspaces: workspaces
        .filter(w => w.is_focused || w.is_active || windows.some(x => x.workspace_id === w.id))
        .sort((a, b) => a.idx - b.idx)
    readonly property var focusedWindow: windows.find(w => w.is_focused) || null

    Variants {
        model: Quickshell.screens
        PanelWindow {
            required property var modelData
            screen: modelData
            anchors { top: true; left: true; right: true }
            implicitHeight: 28
            color: root.c.bg
            WlrLayershell.namespace: "bar"

            RowLayout {
                anchors { fill: parent; leftMargin: 8; rightMargin: 8 }
                spacing: 12

                Row {
                    spacing: 2
                    Repeater {
                        model: root.visibleWorkspaces
                        Rectangle {
                            required property var modelData
                            width: label.implicitWidth + 16
                            height: 28
                            color: "transparent"
                            Text {
                                id: label
                                anchors.centerIn: parent
                                text: modelData.name ?? modelData.idx
                                color: modelData.is_focused ? root.c.accent
                                     : modelData.is_urgent ? root.c.critical : root.c.muted
                                font { family: "JetBrainsMono Nerd Font"; pixelSize: 13 }
                            }
                            Rectangle {
                                visible: modelData.is_focused
                                anchors { bottom: parent.bottom; left: parent.left; right: parent.right }
                                height: 2
                                color: root.c.accent
                            }
                            MouseArea {
                                anchors.fill: parent
                                onClicked: Quickshell.execDetached(["niri", "msg", "action",
                                    "focus-workspace", String(modelData.idx)])
                            }
                        }
                    }
                }

                Text {
                    Layout.fillWidth: true
                    text: root.focusedWindow ? root.focusedWindow.title : ""
                    elide: Text.ElideRight
                    color: root.c.fg
                    font { family: "JetBrainsMono Nerd Font"; pixelSize: 13 }
                }

                Text {
                    id: clock
                    color: root.c.fg
                    font { family: "JetBrainsMono Nerd Font"; pixelSize: 13 }
                    text: Qt.formatDateTime(new Date(), "ddd dd MMM  HH:mm")
                    Timer { interval: 1000; running: true; repeat: true
                            onTriggered: clock.text = Qt.formatDateTime(new Date(), "ddd dd MMM  HH:mm") }
                }

                Text {
                    text: root.layoutName
                    color: root.c.muted
                    font { family: "JetBrainsMono Nerd Font"; pixelSize: 13 }
                }

                Text {
                    readonly property var sink: Pipewire.defaultAudioSink
                    visible: sink !== null
                    color: root.c.fg
                    text: sink ? (sink.audio.muted ? "󰝟 mute" : "󰕾 " + Math.round(sink.audio.volume * 100) + "%") : ""
                    font { family: "JetBrainsMono Nerd Font"; pixelSize: 13 }
                    PwObjectTracker { objects: [Pipewire.defaultAudioSink] }
                }

                Text {
                    readonly property var bat: UPower.displayDevice
                    visible: bat && bat.isLaptopBattery
                    text: bat ? "󰁹 " + Math.round(bat.percentage * 100) + "%" : ""
                    color: bat && bat.percentage < 0.15 ? root.c.critical
                         : bat && bat.percentage < 0.3 ? root.c.warning : root.c.fg
                    font { family: "JetBrainsMono Nerd Font"; pixelSize: 13 }
                }

                Row {
                    spacing: 6
                    Repeater {
                        model: SystemTray.items
                        Image {
                            required property var modelData
                            width: 16; height: 16
                            source: modelData.icon
                            MouseArea {
                                anchors.fill: parent
                                acceptedButtons: Qt.LeftButton | Qt.RightButton
                                onClicked: mouse => mouse.button === Qt.LeftButton
                                    ? modelData.activate()
                                    : modelData.display(parent.QsWindow.window, mouse.x, mouse.y)
                            }
                        }
                    }
                }
            }
        }
    }
}
