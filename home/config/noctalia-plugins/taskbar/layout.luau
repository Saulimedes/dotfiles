--!nonstrict
local state = (noctalia.getenv("XDG_RUNTIME_DIR") or "/tmp") .. "/layout-mode"

function update()
  local floating = (noctalia.readFile(state) or ""):match("^floating") ~= nil
  barWidget.setGlyph(floating and "app-window" or "layout-grid")
  barWidget.setTooltip(floating and "Floating" or "Tiling")
end

function onClick()
  noctalia.runAsync({ "layout-mode", "toggle" }, update)
end

noctalia.setUpdateInterval(1000)
update()
