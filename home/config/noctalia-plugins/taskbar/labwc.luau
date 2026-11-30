--!nonstrict
local PANEL = "local/taskbar:windows"

local groups, order, active = {}, {}, nil
local hovered = nil
local icons = {}

local function icon(app)
  if icons[app] == nil then
    icons[app] = noctalia.appIconPath(app, 36) or noctalia.appIconPath("application-x-executable", 36) or ""
  end
  return icons[app]
end

local function toplevel(action, app)
  noctalia.runAsync({ "wlrctl", "toplevel", action, "app_id:" .. app })
end

local function cycle()
  noctalia.runAsync({ "wtype", "-M", "alt", "-k", "grave", "-m", "alt" })
end

local function open(app)
  local selected = noctalia.state.get("app")
  local shown = noctalia.state.get("open")
  noctalia.state.set("app", app)
  if not shown or selected == app then
    noctalia.togglePanel(PANEL)
  end
end

local function render()
  local children = {}
  local titleWidth = math.min(200, 520 - 48 * #order)
  for _, app in ipairs(order) do
    local focused = active and active.app == app
    local items = { ui.image({ key = "icon", path = icon(app), width = 18, height = 18 }) }
    if #groups[app] > 1 then
      table.insert(items, ui.label({ key = "count", text = tostring(#groups[app]) }))
    end
    if focused and titleWidth >= 60 then
      table.insert(items, ui.label({ key = "title", text = active.title, maxWidth = titleWidth, maxLines = 1 }))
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
      onClick = function() open(app) end,
      onHover = function(state)
        if state == "true" then hovered = app elseif hovered == app then hovered = nil end
        render()
      end,
    }, items))
  end
  barWidget.render(ui.row({ key = "root", gap = 6, align = "center" }, children))
end

local function update_windows(line)
  local lines = noctalia.json.decode(line)
  if not lines then return end
  groups, active = {}, nil
  local seen, windows, current = {}, {}, false
  for _, l in ipairs(lines) do
    local app, title = l:match("^(.-): (.*)$")
    if l == ">>" then
      current = true
    elseif app and current then
      active = { app = app, title = title }
    elseif app then
      if not groups[app] then
        groups[app] = {}
        table.insert(seen, app)
      end
      table.insert(groups[app], title)
    end
  end
  -- keep each app where it first appeared
  local kept, placed = {}, {}
  for _, list in ipairs({ order, seen }) do
    for _, app in ipairs(list) do
      if groups[app] and not placed[app] then
        placed[app] = true
        table.insert(kept, app)
      end
    end
  end
  order = kept
  for _, app in ipairs(order) do
    table.sort(groups[app])
    local marked = false
    for _, title in ipairs(groups[app]) do
      local focused = not marked and active ~= nil and active.app == app and active.title == title
      marked = marked or focused
      table.insert(windows, { app = app, title = title, focused = focused })
    end
  end
  noctalia.state.set("windows", windows)
  render()
end

function onScroll()
  if active and hovered == active.app then cycle() end
end

function onRightClick()
  if hovered then toplevel("minimize", hovered) end
end

noctalia.runStream([[prev=-; while :; do cur=$(wlrctl toplevel list; echo '>>'; wlrctl toplevel list state:active); if [ "$cur" != "$prev" ]; then prev=$cur; printf '%s' "$cur" | jq -Rsc 'split("\n")'; fi; sleep 0.5; done]], update_windows)
render()
