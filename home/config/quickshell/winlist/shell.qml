import Quickshell
import Quickshell.Io
import Quickshell.Wayland
import QtQuick
import QtQuick.Layouts

ShellRoot {
    id: root

    readonly property bool niri: !!Quickshell.env("NIRI_SOCKET")
    property var mru: []
    property var items: []
    property int sel: 0
    property bool shown: false
    property int queued: 0
    property var pending: null

    function build() {
        const cur = ToplevelManager.toplevels.values;
        const out = root.mru.filter(t => cur.includes(t));
        for (const t of cur)
            if (!out.includes(t)) out.push(t);
        return out.map(t => ({ title: t.title, appId: t.appId }));
    }

    function open(list) {
        items = list;
        const d = queued;
        queued = 0;
        if (items.length === 0) return;
        sel = items.length > 1 ? (d > 0 ? 1 : items.length - 1) : 0;
        waitAlt.running = true;
        shown = true;
        focusWindow(items[sel]);
    }

    function step(d) {
        if (shown) {
            sel = (sel + d + items.length) % items.length;
            focusWindow(items[sel]);
            return;
        }
        queued = d;
        if (niri) {
            if (!listProc.running) listProc.running = true;
        } else {
            open(build());
        }
    }

    function commit() {
        if (!shown) return;
        waitAlt.running = false;
        shown = false;
        focusWindow(items[sel]);
    }

    function cancel() {
        waitAlt.running = false;
        shown = false;
        focusWindow(items[0]);
    }

    function focusWindow(it) {
        if (!it) return;
        if (focusProc.running) { pending = it; return; }
        focusProc.command = it.id !== undefined
            ? ["niri", "msg", "action", "focus-window", "--id", String(it.id)]
            : ["wlrctl", "toplevel", "focus", "app_id:" + it.appId, "title:" + it.title];
        focusProc.running = true;
    }

    function ts(w) {
        const t = w.focus_timestamp;
        return t ? t.secs * 1e9 + t.nanos : 0;
    }

    Process {
        id: listProc
        command: ["niri", "msg", "--json", "windows"]
        stdout: StdioCollector {
            onStreamFinished: {
                const all = JSON.parse(text).sort((a, b) => root.ts(b) - root.ts(a));
                root.open(all.map(w => ({ id: w.id, title: w.title || "", appId: w.app_id || "" })));
            }
        }
    }

    Process {
        id: waitAlt
        command: ["waitalt"]
        onExited: code => { if (code === 0) root.commit(); }
    }

    Process {
        id: focusProc
        onExited: {
            const it = root.pending;
            root.pending = null;
            if (it) root.focusWindow(it);
        }
    }

    Connections {
        target: ToplevelManager
        function onActiveToplevelChanged() {
            const a = ToplevelManager.activeToplevel;
            if (!a || root.shown || root.niri) return;
            root.mru = [a].concat(root.mru.filter(t => t !== a));
        }
    }

    IpcHandler {
        target: "switcher"
        function next(): void { root.step(1); }
        function prev(): void { root.step(-1); }
        function commit(): void { root.commit(); }
        function cancel(): void { root.cancel(); }
    }

    PanelWindow {
        id: win
        visible: root.shown
        color: "transparent"
        exclusionMode: ExclusionMode.Ignore
        anchors { top: true; bottom: true; left: true; right: true }
        WlrLayershell.layer: WlrLayer.Overlay
        WlrLayershell.keyboardFocus: WlrKeyboardFocus.None
        WlrLayershell.namespace: "winlist"

        MouseArea {
            anchors.fill: parent
            onClicked: root.cancel()
        }

        Rectangle {
            anchors.centerIn: parent
            width: 560
            height: Math.min(root.items.length, 12) * 48 + 24
            radius: 14
            color: "#d916161e"
            border.color: "#33ffffff"
            border.width: 1

            ListView {
                anchors.fill: parent
                anchors.margins: 12
                model: root.items
                currentIndex: root.sel
                clip: true
                interactive: false
                onCurrentIndexChanged: positionViewAtIndex(currentIndex, ListView.Contain)

                delegate: Rectangle {
                    required property var modelData
                    required property int index
                    width: ListView.view.width
                    height: 48
                    radius: 10
                    color: index === root.sel ? "#667aa2f7" : "transparent"

                    RowLayout {
                        anchors.fill: parent
                        anchors.leftMargin: 12
                        anchors.rightMargin: 12
                        spacing: 12

                        Image {
                            Layout.preferredWidth: 28
                            Layout.preferredHeight: 28
                            source: Quickshell.iconPath(modelData.appId, "application-x-executable")
                            sourceSize.width: 28
                            sourceSize.height: 28
                        }
                        Text {
                            Layout.fillWidth: true
                            text: modelData.title || modelData.appId
                            elide: Text.ElideRight
                            color: "#e6e9f5"
                            font.pixelSize: 15
                            font.bold: index === root.sel
                        }
                        Text {
                            text: modelData.appId
                            color: "#8890b0"
                            font.pixelSize: 12
                        }
                    }
                }
            }
        }
    }
}
