import Quickshell
import Quickshell.Io
import Quickshell.Wayland
import QtQuick
import QtQuick.Layouts

ShellRoot {
    id: root

    property var mru: []
    property var items: []
    property int sel: 0
    property bool shown: false

    function build() {
        const cur = ToplevelManager.toplevels.values;
        const out = root.mru.filter(t => cur.includes(t));
        for (const t of cur)
            if (!out.includes(t)) out.push(t);
        return out;
    }

    function step(d) {
        if (!shown) {
            items = build();
            if (items.length === 0) return;
            sel = items.length > 1 ? (d > 0 ? 1 : items.length - 1) : 0;
            waitAlt.running = true;
            previewTimer.restart();
            shown = true;
            return;
        }
        sel = (sel + d + items.length) % items.length;
        previewTimer.restart();
    }

    function commit() {
        if (!shown) return;
        waitAlt.running = false;
        previewTimer.stop();
        const t = items[sel];
        shown = false;
        if (t) activateTimer.target = t, activateTimer.start();
    }

    function cancel() {
        waitAlt.running = false;
        previewTimer.stop();
        const t = items[0];
        shown = false;
        if (t) activateTimer.target = t, activateTimer.start();
    }

    function focusWindow(t) {
        if (!t) return;
        focusProc.running = false;
        focusProc.command = ["wlrctl", "toplevel", "focus", "app_id:" + t.appId, "title:" + t.title];
        focusProc.running = true;
    }

    Timer {
        id: activateTimer
        property var target
        interval: 200
        onTriggered: root.focusWindow(target)
    }

    Timer {
        id: previewTimer
        interval: 80
        onTriggered: root.focusWindow(root.items[root.sel])
    }

    Process {
        id: waitAlt
        command: ["waitalt"]
        onExited: code => { if (code === 0) root.commit(); }
    }

    Process {
        id: focusProc
    }

    Connections {
        target: ToplevelManager
        function onActiveToplevelChanged() {
            const a = ToplevelManager.activeToplevel;
            if (!a || root.shown) return;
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
        WlrLayershell.keyboardFocus: WlrKeyboardFocus.Exclusive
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

            FocusScope {
                anchors.fill: parent
                focus: true

                Keys.onPressed: event => {
                    if (event.key === Qt.Key_Tab || event.key === Qt.Key_Down)
                        root.step(1);
                    else if (event.key === Qt.Key_Backtab || event.key === Qt.Key_Up)
                        root.step(-1);
                    else if (event.key === Qt.Key_Escape)
                        root.cancel();
                    else if (event.key === Qt.Key_Return || event.key === Qt.Key_Enter)
                        root.commit();
                    event.accepted = true;
                }
                Keys.onReleased: event => {
                    if (event.key === Qt.Key_Alt || event.key === Qt.Key_Meta)
                        root.commit();
                }

                ListView {
                    id: list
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
}
