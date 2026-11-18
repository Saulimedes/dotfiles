pragma Singleton
// Bar options that survive a restart: ~/.local/state/quickshell-bar.json
import Quickshell
import Quickshell.Io
import QtQuick

Singleton {
    id: root
    property bool weekNumbers: false

    function save() { file.setText(JSON.stringify({ weekNumbers: weekNumbers })) }

    FileView {
        id: file
        path: Quickshell.env("HOME") + "/.local/state/quickshell-bar.json"
        onLoaded: { try { root.weekNumbers = !!JSON.parse(text()).weekNumbers } catch (e) { } }
    }
}
