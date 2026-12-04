-- Adjusts the one-page guide for its PDF version (Typst).
-- * Links to other pages of the site become full web addresses.
-- * Evidence labels ([Simulation] etc.), action phrases and card numbers get
--   simple print styling instead of the website's CSS.

local SITE = "https://hambrecht.github.io/mri/"
local BASE = "guide/" -- folder of the page being converted, relative to the site root

local function resolve(target)
  if target:match("^#") or target:match("^%a[%w+.-]*:") then return target end
  local path, frag = target:match("^([^#]*)(#?.*)$")
  path = path:gsub("%.qmd$", ".html"):gsub("%.ipynb$", ".html")
  local parts = {}
  for p in (BASE .. path):gmatch("[^/]+") do
    if p == ".." then table.remove(parts) elseif p ~= "." then table.insert(parts, p) end
  end
  local url = SITE .. table.concat(parts, "/")
  url = url:gsub("index%.html$", "")
  return url .. frag
end

function Link(el)
  el.target = resolve(el.target)
  return el
end

-- Front matter for the Typst template (_tools/typst/typst-template.typ):
-- the version number from the page metadata (guide-version) and the
-- disclaimer section (div #disclaimer) are handed over through Typst states,
-- so the text lives only in the guide's source files.
function Pandoc(doc)
  local front = {}
  local version = doc.meta["guide-version"]
  if version then
    table.insert(front, pandoc.RawBlock("typst",
      '#guide-version.update("' .. pandoc.utils.stringify(version) .. '")'))
  end
  local body = pandoc.List()
  for _, blk in ipairs(doc.blocks) do
    if blk.t == "Div" and blk.identifier == "disclaimer" then
      table.insert(front, pandoc.RawBlock("typst", "#guide-disclaimer.update["))
      for _, b in ipairs(blk.content) do
        if b.t ~= "Header" then table.insert(front, b) end
      end
      table.insert(front, pandoc.RawBlock("typst", "]"))
    else
      body:insert(blk)
    end
  end
  doc.blocks = pandoc.List(front) .. body
  return doc
end

-- "In short" summaries: tinted box, as on the website
function Div(el)
  if el.classes:includes("in-short") then
    return {
      pandoc.RawBlock("typst", '#block(fill: rgb("#f1f5ef"), stroke: (left: 3pt + rgb("#00452c")), inset: (x: 12pt, y: 10pt), width: 100%, breakable: false, below: 1.6em)['),
      table.unpack(el.content),
      pandoc.RawBlock("typst", "]"),
    }
  end
  -- Tables taller than a page: allow this one to break (all others stay whole)
  if el.classes:includes("long-table") then
    return {
      pandoc.RawBlock("typst", "#guide-long-table.update(true)\n#[\n#show figure: set block(breakable: true)\n#set table.cell(breakable: false)"),
      table.unpack(el.content),
      pandoc.RawBlock("typst", "]\n#guide-long-table.update(false)"),
    }
  end
end

function Span(el)
  if el.classes:includes("ev") then
    -- plain grey text in brackets (no italics in body text)
    local out = pandoc.Inlines({ pandoc.RawInline("typst", "#text(fill: luma(85))["), pandoc.Str("[") })
    out:extend(el.content)
    out:extend({ pandoc.Str("]"), pandoc.RawInline("typst", "]") })
    return out
  elseif el.classes:includes("action") then
    return pandoc.Strong(el.content)
  elseif el.classes:includes("card-num") then
    return pandoc.Inlines(el.content .. { pandoc.Str("."), pandoc.Space() })
  end
end
