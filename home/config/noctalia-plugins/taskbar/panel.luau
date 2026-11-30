--!nonstrict
local app = nil
local buffers = {}
local isOpen = false

local render

local function row(key, leading, text, onClick, trailing, highlighted)
  local items = {
    leading,
    ui.label({ key = "text", text = text, maxLines = 1, flexGrow = 1 }),
  }
  if trailing then table.insert(items, trailing) end
  return ui.row({
    key = key, gap = 10, align = "center", paddingH = 10, minHeight = 34, radius = 8,
    fill = highlighted and "primary/0.28" or "surface_container/0.6",
    onClick = onClick,
  }, items)
end

function render()
  if not isOpen then return end
  local children = {}
  for i, w in ipairs(noctalia.state.get("windows") or {}) do
    if w.app == app then
      table.insert(children, row(
        "w" .. (w.id or i),
        ui.label({ key = "ws", text = w.workspace and tostring(w.workspace) or "", width = 14, color = "on_surface_variant" }),
        w.title ~= "" and w.title or w.app,
        function()
          if w.id then
            noctalia.runAsync({ "niri", "msg", "action", "focus-window", "--id", tostring(w.id) })
          else
            noctalia.runAsync({ "wlrctl", "toplevel", "focus", "app_id:" .. w.app, "title:" .. w.title })
          end
          panel.close()
        end,
        w.id and ui.button({
          key = "close", glyph = "x", variant = "ghost", controlSize = "sm",
          onClick = function()
            noctalia.runAsync({ "niri", "msg", "action", "close-window", "--id", tostring(w.id) })
          end,
        }),
        w.focused
      ))
    end
  end
  if app == "emacs" and #buffers > 0 then
    table.insert(children, ui.label({ key = "heading", text = "Buffers", fontSize = 11, color = "on_surface_variant" }))
    for _, b in ipairs(buffers) do
      table.insert(children, row(
        "b" .. b.name,
        ui.glyph({
          key = "state", size = 14, color = "on_surface_variant",
          name = b.modified and "pencil" or (b.shown and "eye" or "file"),
        }),
        b.name,
        function()
          noctalia.runAsync({ "emacs-jump", b.name })
          panel.close()
        end
      ))
    end
  end
  if #children == 0 then
    table.insert(children, ui.label({ key = "empty", text = "No windows" }))
  end
  panel.render(ui.column({ key = "list", gap = 4, padding = 8 }, children))
end

local function loadBuffers()
  buffers = {}
  if app ~= "emacs" then return end
  noctalia.runAsync({ "timeout", "1", "emacsclient", "-a", "false", "--eval", "(my/niri-buffers)" }, function(result)
    local text = result.exitCode == 0 and noctalia.json.decode(result.stdout)
    local list = text and noctalia.json.decode(text)
    if list then
      buffers = list
      render()
    end
  end)
end

noctalia.state.watch("app", function(value)
  if isOpen and value ~= app then
    app = value
    loadBuffers()
    render()
  end
end)

noctalia.state.watch("windows", function()
  render()
end)

function onOpen()
  isOpen = true
  app = noctalia.state.get("app")
  noctalia.state.set("open", true)
  loadBuffers()
  render()
end

function onClose()
  isOpen = false
  noctalia.state.set("open", false)
end
