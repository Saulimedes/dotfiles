// Music player as a bar widget: click play/pause, right-click next.
import Quickshell.Services.Mpris
import QtQuick
import ".."

Pill {
    readonly property var players: Mpris.players.values
    readonly property var player: players.find(p => p.isPlaying) || players[0] || null
    visible: player !== null && player.trackTitle !== ""
    Label { icon: true; text: player && player.isPlaying ? "󰏤" : "󰐊" }
    Label {
        width: Math.min(implicitWidth, 160)
        elide: Text.ElideRight
        text: player ? player.trackTitle : ""
    }
    onClicked: mouse => {
        if (mouse.button === Qt.RightButton) { if (player.canGoNext) player.next() }
        else if (player.canTogglePlaying) player.togglePlaying()
    }
}
