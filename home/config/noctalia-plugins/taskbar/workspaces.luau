--!nonstrict
local COUNT = 5
local output = barWidget.outputName()
local spaces = {}

local function niri(...)
  noctalia.runAsync({ "niri", "msg", "action", ... })
end

local function render()
  local children = {}
  for _, ws in ipairs(spaces) do
    local active = ws.is_active
    local items = {}
    if active then
      items[1] = ui.label({ key = "name", text = ws.name or tostring(ws.idx), color = "on_primary" })
    end
    table.insert(children, ui.row({
      key = "w" .. ws.idx,
      width = active and 28 or 14,
      height = active and 20 or 14,
      radius = active and 10 or 7,
      align = "center",
      justify = "center",
      fill = active and "primary" or (ws.active_window_id and "outline_variant" or "surface_container"),
      onClick = function() niri("focus-workspace", tostring(ws.idx)) end,
    }, items))
  end
  barWidget.render(ui.row({ key = "root", gap = 6, align = "center" }, children))
end

local function refresh()
  noctalia.runAsync({ "niri", "msg", "--json", "workspaces" }, function(result)
    local all = result.exitCode == 0 and noctalia.json.decode(result.stdout)
    if not all then return end
    spaces = {}
    for _, ws in ipairs(all) do
      if (output == nil or ws.output == output) and (ws.idx <= COUNT or ws.is_active) then
        table.insert(spaces, ws)
      end
    end
    table.sort(spaces, function(a, b) return a.idx < b.idx end)
    render()
  end)
end

function onScroll(_, steps)
  niri(steps > 0 and "focus-workspace-down" or "focus-workspace-up")
end

function update()
  output = barWidget.outputName() or output
  refresh()
end

noctalia.setUpdateInterval(10000)
noctalia.runStream("while :; do niri msg --json event-stream | stdbuf -oL cut -c1-24 | grep --line-buffered Workspace; sleep 2; done", refresh)
refresh()
