--!nonstrict
local PANEL = "local/taskbar:windows"

local groups = {}
local activeWorkspace = nil
local hovered = nil
local output = barWidget.outputName()
local busy, dirty = false, false
local icons = {}

local function icon(app)
  if icons[app] == nil then
    icons[app] = noctalia.appIconPath(app, 36) or noctalia.appIconPath("application-x-executable", 36) or ""
  end
  return icons[app]
end

local function used(w)
  local t = w.focus_timestamp
  return t and t.secs + t.nanos / 1e9 or 0
end

local function focus(w)
  noctalia.runAsync({ "niri", "msg", "action", "focus-window", "--id", tostring(w.id) })
end

local function cycle(app, step)
  local list = groups[app]
  if not list then return end
  for i, w in ipairs(list) do
    if w.is_focused then
      focus(list[(i - 1 + step) % #list + 1])
      return
    end
  end
  local latest = list[1]
  for _, w in ipairs(list) do
    if used(w) > used(latest) then latest = w end
  end
  focus(latest)
end

local function open(app)
  local selected = noctalia.state.get("app")
  local shown = noctalia.state.get("open")
  noctalia.state.set("app", app)
  if not shown or selected == app then
    noctalia.togglePanel(PANEL)
  end
end

local order = {}

local function render()
  local children = {}
  local titleWidth = math.min(200, 520 - 48 * #order)
  for _, app in ipairs(order) do
    local list = groups[app]
    local focused, here = nil, false
    for _, w in ipairs(list) do
      if w.is_focused then focused = w end
      if w.workspace_id == activeWorkspace then here = true end
    end
    local items = { ui.image({ key = "icon", path = icon(app), width = 18, height = 18 }) }
    if #list > 1 then
      table.insert(items, ui.label({ key = "count", text = tostring(#list) }))
    end
    if focused and titleWidth >= 60 then
      table.insert(items, ui.label({ key = "title", text = focused.title or app, maxWidth = titleWidth, maxLines = 1 }))
    end
    local shown = (focused or hovered == app) and 1 or 0
    local function bracket(key, text)
      return ui.label({
        key = key,
        text = text,
        color = focused and "primary" or "on_surface_variant",
        fontFamily = "BerkeleyMono Nerd Font",
        opacity = shown,
      })
    end
    table.insert(items, 1, bracket("open", "["))
    table.insert(items, bracket("close", "]"))
    table.insert(children, ui.row({
      key = app,
      height = 22,
      gap = 4,
      align = "center",
      justify = "center",
      opacity = here and 1 or 0.5,
      onClick = function() open(app) end,
      onHover = function(state)
        if state == "true" then hovered = app elseif hovered == app then hovered = nil end
        render()
      end,
    }, items))
  end
  barWidget.render(ui.row({ key = "root", gap = 6, align = "center" }, children))
end

local function apply(windows, workspaces)
  local mine = {}
  for _, ws in ipairs(workspaces) do
    if output == nil or ws.output == output then
      mine[ws.id] = ws.idx
      if ws.is_active then activeWorkspace = ws.id end
    end
  end
  table.sort(windows, function(a, b) return a.id < b.id end)
  groups, order = {}, {}
  local published = {}
  for _, w in ipairs(windows) do
    local title = w.title or ""
    local popup = title == "emacs-launcher" or title == "emacs-windows" or title == "emacs-power"
      or title == "emacs-capture" or title == "emacs-clipboard" or title == "emacs-displays"
    if mine[w.workspace_id] and not popup then
      local app = w.app_id or ""
      if not groups[app] then
        groups[app] = {}
        table.insert(order, app)
      end
      table.insert(groups[app], w)
      table.insert(published, {
        id = w.id, app = app, title = title, focused = w.is_focused, workspace = mine[w.workspace_id],
      })
    end
  end
  noctalia.state.set("windows", published)
  render()
end

local function refresh()
  if busy then
    dirty = true
    return
  end
  busy = true
  noctalia.runAsync({ "niri", "msg", "--json", "windows" }, function(w)
    noctalia.runAsync({ "niri", "msg", "--json", "workspaces" }, function(s)
      busy = false
      local windows = w.exitCode == 0 and noctalia.json.decode(w.stdout)
      local workspaces = s.exitCode == 0 and noctalia.json.decode(s.stdout)
      if windows and workspaces then apply(windows, workspaces) end
      if dirty then
        dirty = false
        refresh()
      end
    end)
  end)
end

function onScroll(_, steps)
  if hovered then cycle(hovered, steps > 0 and 1 or -1) end
end

function onRightClick()
  local list = hovered and groups[hovered]
  if not list then return end
  if #list == 1 then
    noctalia.runAsync({ "niri", "msg", "action", "close-window", "--id", tostring(list[1].id) })
  else
    open(hovered)
  end
end

function update()
  output = barWidget.outputName() or output
  refresh()
end

noctalia.setUpdateInterval(10000)
noctalia.runStream("while :; do niri msg --json event-stream | stdbuf -oL cut -c1-64; sleep 2; done", refresh)
refresh()
