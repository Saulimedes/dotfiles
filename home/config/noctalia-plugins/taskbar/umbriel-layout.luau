--!nonstrict
local glyphs = { scrolling = "layout-columns", dwindle = "layout-dashboard", master = "layout-sidebar", stacking = "app-window" }

function update()
  noctalia.runAsync({ "umbriel", "workspaces" }, function(result)
    local mode = string.match(result.stdout or "", "%[(%a+)%] %(focused%)")
    if mode then
      barWidget.setGlyph(glyphs[mode] or "layout-grid")
      barWidget.setTooltip(mode)
    end
  end)
end

local function set(modes)
  noctalia.runAsync({ "umbriel", "msg", "workspace-set-layout", "toggle", table.unpack(modes) }, update)
end

function onClick()
  set({ "scrolling", "dwindle", "master", "stacking" })
end

function onRightClick()
  set({ "scrolling", "stacking" })
end

noctalia.setUpdateInterval(1000)
update()
