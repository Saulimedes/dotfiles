pragma Singleton
// niri state over its IPC. Any event from `niri msg event-stream` refetches the small
// lists: cheap, and always consistent.
import Quickshell
import Quickshell.Io
import QtQuick

Singleton {
    id: root

    property var workspaces: []
    property var windows: []
    property string layout: ""

    // occupied or focused ones only: the nine fixed workspaces would fill the bar
    readonly property var shownWorkspaces: workspaces
        .filter(w => w.name !== "stash" && (w.is_focused || w.is_active || windows.some(x => x.workspace_id === w.id)))
        .sort((a, b) => a.idx - b.idx)
    // our own Emacs popups are not taskbar material
    readonly property var taskWindows: windows
        .filter(w => !/^emacs-(launcher|windows|power|clipboard|capture)$/.test(w.title || ""))
        .sort((a, b) => a.id - b.id)
    readonly property var currentWorkspace: workspaces.find(w => w.is_focused) || null
    readonly property var focused: windows.find(w => w.is_focused) || null
    // "org.gnome.Nautilus" -> "Nautilus", the way a macOS menu bar names the app
    readonly property string appName: {
        if (!focused || !focused.app_id) return "Desktop"
        const last = focused.app_id.split(".").pop()
        return last.charAt(0).toUpperCase() + last.slice(1)
    }

    // per monitor: niri keeps workspaces (and so windows) on one output each
    function workspacesFor(output) {
        return shownWorkspaces.filter(w => w.output === output)
    }
    function tasksFor(output) {
        const ids = workspaces.filter(w => w.output === output && w.name !== "stash").map(w => w.id)
        return taskWindows.filter(w => ids.includes(w.workspace_id))
    }

    // is the window on the workspace currently shown on that output?
    function activeOn(output, workspaceId) {
        const w = workspaces.find(x => x.output === output && x.is_active)
        return w ? w.id === workspaceId : false
    }

    function action(...args) { Quickshell.execDetached(["niri", "msg", "action", ...args]) }

    Process {
        id: ws
        command: ["niri", "msg", "--json", "workspaces"]
        stdout: StdioCollector { onStreamFinished: { try { root.workspaces = JSON.parse(text) } catch (e) { } } }
    }
    Process {
        id: win
        command: ["niri", "msg", "--json", "windows"]
        stdout: StdioCollector { onStreamFinished: { try { root.windows = JSON.parse(text) } catch (e) { } } }
    }
    Process {
        id: kb
        command: ["niri", "msg", "--json", "keyboard-layouts"]
        stdout: StdioCollector {
            onStreamFinished: {
                try {
                    const k = JSON.parse(text)
                    root.layout = ["us", "de"][k.current_idx] // layouts from niri config.kdl
                } catch (e) { }
            }
        }
    }
    function refresh() { ws.running = true; win.running = true; kb.running = true }

    Timer { id: debounce; interval: 30; onTriggered: root.refresh() }
    Timer { id: restart; interval: 1000; onTriggered: events.running = true }
    Process {
        id: events
        running: true
        command: ["niri", "msg", "--json", "event-stream"]
        stdout: SplitParser { onRead: debounce.restart() }
        onExited: restart.start()
    }
    Component.onCompleted: refresh()
}
