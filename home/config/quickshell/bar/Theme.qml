pragma Singleton
// Palette from ~/.config/theme/quickshell.json (rewritten by `theme`, live) plus the
// translucent surfaces derived from it. Shapes follow a macOS menu bar.
import Quickshell
import Quickshell.Io
import QtQuick

Singleton {
    id: root

    property color bg: "#1a1b26"
    property color fg: "#c0caf5"
    property color muted: "#565f89"
    property color accent: "#7aa2f7"
    property color warning: "#e0af68"
    property color critical: "#f7768e"

    readonly property color barBg: Qt.alpha(bg, 0.82)
    readonly property color barBorder: Qt.alpha(fg, 0.16)
    readonly property color hover: Qt.alpha(fg, 0.12)
    readonly property color pill: Qt.alpha(accent, 0.28)

    readonly property string font: "Inter"
    readonly property string iconFont: "JetBrainsMono Nerd Font"
    readonly property int barHeight: 30
    readonly property int fontSize: 14

    FileView {
        path: Quickshell.env("HOME") + "/.config/theme/quickshell.json"
        watchChanges: true
        onFileChanged: reload()
        onLoaded: {
            try {
                const c = JSON.parse(text())
                root.bg = c.bg; root.fg = c.fg; root.muted = c.muted
                root.accent = c.accent; root.warning = c.warning; root.critical = c.critical
            } catch (e) { }
        }
    }
}
