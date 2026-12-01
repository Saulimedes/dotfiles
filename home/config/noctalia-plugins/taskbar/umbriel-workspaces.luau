--!nonstrict
local output = barWidget.outputName()
local workspaces = {}

local function render()
  local children, extra = {}, false
  for _, ws in ipairs(workspaces) do
    local here = output == nil or ws.output == output
    if here and (ws.active or ws.occupied or ws.urgent) then
      extra = extra or ws.index > 1
      table.insert(children, ui.row({
        key = ws.id,
        width = ws.active and 42 or 20,
        height = 20,
        radius = 10,
        align = "center",
        justify = "center",
        fill = ws.urgent and "error" or ws.active and "primary" or "outline_variant",
        onClick = function()
          noctalia.runAsync({ "umbriel", "msg", "workspace-switch", ws.name })
        end,
      }, {
        ui.label({
          key = "name",
          text = ws.name,
          color = ws.urgent and "on_error" or ws.active and "on_primary" or "on_surface",
        }),
      }))
    end
  end
  barWidget.setVisible(extra)
  barWidget.render(ui.row({ key = "root", gap = 4, align = "center" }, children))
end

function update()
  output = barWidget.outputName() or output
  render()
end

noctalia.runStream("umbriel subscribe workspaces", function(line)
  local event = noctalia.json.decode(line)
  if event and event.data then
    workspaces = event.data
    render()
  end
end)
render()
