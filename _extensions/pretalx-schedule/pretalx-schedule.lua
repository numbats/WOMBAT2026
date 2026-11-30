-- Embeds the WOMBAT fork of the pretalx schedule widget.
--
-- Usage: put configuration in the page (or project) metadata
--
--   pretalx-schedule:
--     event-url: https://pretalx.example.org/my-event/   # required
--     format: grid            # grid (default) or list
--     locale: en
--     version: ""             # a specific schedule release, default latest
--     date-filter: ""         # comma-separated YYYY-MM-DD dates to show
--     room-filter: ""         # comma-separated room ids to show
--     slides:                 # optional slide buttons, keyed by session code
--       ABC123:
--         pdf: https://example.org/slides.pdf
--         html: https://example.org/slides/
--
-- then place {{< pretalx-schedule >}} where the schedule should appear.
-- Any scalar option can also be given (or overridden) as a shortcode
-- argument, e.g. {{< pretalx-schedule format="list" >}}.

local OPTIONS = { "event-url", "format", "locale", "version", "date-filter", "room-filter" }

local function stringify(value)
  if value == nil then return nil end
  local s = pandoc.utils.stringify(value)
  if s == "" then return nil end
  return s
end

local function escape_attr(s)
  return (s:gsub("&", "&amp;"):gsub('"', "&quot;"):gsub("<", "&lt;"):gsub(">", "&gt;"))
end

-- MetaMap of { code = { pdf = ..., html = ... } } -> plain Lua table
local function slides_table(meta_slides)
  local result = {}
  local count = 0
  if meta_slides == nil then return result, count end
  for code, links in pairs(meta_slides) do
    local entry = {}
    local has_link = false
    if type(links) == "table" then
      for _, kind in ipairs({ "pdf", "html" }) do
        local url = stringify(links[kind])
        if url then
          entry[kind] = url
          has_link = true
        end
      end
    end
    if has_link then
      result[tostring(code)] = entry
      count = count + 1
    end
  end
  return result, count
end

return {
  ["pretalx-schedule"] = function(args, kwargs, meta)
    if not quarto.doc.is_format("html:js") then
      return pandoc.Null()
    end

    local config = meta["pretalx-schedule"] or {}
    local attrs = {}
    for _, name in ipairs(OPTIONS) do
      local value = stringify(kwargs[name]) or stringify(config[name])
      if value then attrs[name] = value end
    end

    if not attrs["event-url"] then
      quarto.log.error("pretalx-schedule: no event-url given in the `pretalx-schedule` metadata or shortcode arguments")
      return pandoc.Null()
    end
    -- The widget builds API URLs by appending to the event URL.
    if not attrs["event-url"]:match("/$") then
      attrs["event-url"] = attrs["event-url"] .. "/"
    end

    local slides, count = slides_table(config["slides"])
    if count > 0 then
      attrs["slides"] = quarto.json.encode(slides)
    end

    quarto.doc.add_html_dependency({
      name = "pretalx-schedule",
      version = "0.1.0",
      scripts = { { path = "pretalx-schedule.min.js", afterBody = true } },
    })

    local parts = { "<pretalx-schedule" }
    for _, name in ipairs({ "event-url", "format", "locale", "version", "date-filter", "room-filter", "slides" }) do
      if attrs[name] then
        table.insert(parts, string.format(' %s="%s"', name, escape_attr(attrs[name])))
      end
    end
    table.insert(parts, "></pretalx-schedule>")
    return pandoc.RawBlock("html", table.concat(parts))
  end
}
