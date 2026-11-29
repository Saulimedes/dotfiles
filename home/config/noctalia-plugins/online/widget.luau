local url = "http://nmcheck.gnome.org/check_network_status.txt"
local states = {
  portal = { "world-exclamation", "Login page required" },
  limited = { "world-exclamation", "Connected, no internet" },
  none = { "world-off", "Offline" },
}

barWidget.setVisible(false)

function update()
  noctalia.setUpdateInterval(10000)
  noctalia.runAsync({ "nmcli", "networking", "connectivity" }, function(result)
    local state = states[string.match(result.stdout or "", "%a+")]
    barWidget.setVisible(state ~= nil)
    if state then
      barWidget.setGlyph(state[1])
      barWidget.setGlyphColor("error")
      barWidget.setTooltip(state[2])
    end
  end)
end

function onClick()
  noctalia.runAsync({ "xdg-open", url })
end
