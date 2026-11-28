import Quickshell
import Quickshell.Services.Pipewire
import QtQuick
import ".."

Pill {
    readonly property var sink: Pipewire.defaultAudioSink
    readonly property real vol: sink && sink.audio ? sink.audio.volume : 0
    visible: sink !== null
    PwObjectTracker { objects: [Pipewire.defaultAudioSink] }
    Label {
        icon: true
        text: sink && sink.audio && sink.audio.muted ? "󰝟" : vol > 0.6 ? "󰕾" : vol > 0.2 ? "󰖀" : "󰕿"
    }
    Label { text: Math.round(vol * 100) + "%" }
    onClicked: mouse => Quickshell.execDetached(mouse.button === Qt.RightButton ? ["pavucontrol"] : ["noctalia", "msg", "panel-toggle", "control-center", "audio"])
    onWheel: w => { if (sink && sink.audio) sink.audio.volume = Math.max(0, Math.min(1, vol + (w.angleDelta.y > 0 ? 0.05 : -0.05))) }
}
