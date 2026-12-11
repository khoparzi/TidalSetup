-- ~/Dev/TidalSetup/luasnippets/tidal.lua
-- Dynamically generates LuaSnip snippets from Tidal drum, melody, and chord pattern directories

local ls = require("luasnip")
local s = ls.snippet
local t = ls.text_node
local d = ls.dynamic_node
local sn = ls.snippet_node

local uv = vim.uv or vim.loop

local sources = {
  {
    dir = vim.fn.expand("~/Dev/tidal-drum-patterns/Sound/Tidal/Drum"),
    prefix = "",
    pattern_re = '^%s*([%w_]+)%s*=%s*"(.-)"%s*::%s*Pattern%s+Bool',
    label = "drum",
  },
  {
    dir = vim.fn.expand("~/Dev/TidalSetup/patterns/melodies"),
    prefix = "mel-",
    pattern_re = '^%s*([%w_]+)%s*=%s*"(.-)"',
    label = "melody",
  },
  {
    dir = vim.fn.expand("~/Dev/TidalSetup/patterns/progs"),
    prefix = "prog-",
    pattern_re = '^%s*([%w_]+)%s*=%s*"(.-)"',
    label = "prog",
  },
}

local snippets = {}

--- Return true when the cursor sits inside an odd number of double quotes on the current line.
local function in_quotes()
  local col = vim.api.nvim_win_get_cursor(0)[2]
  local before = vim.api.nvim_get_current_line():sub(1, col)
  local _, count = before:gsub('"', "")
  return count % 2 == 1
end

local function load_source(src)
  local handle = uv.fs_scandir(src.dir)
  if not handle then
    return
  end

  while true do
    local fname, ftype = uv.fs_scandir_next(handle)
    if not fname then
      break
    end

    local is_pattern_file = (fname:match("%.hs$") or fname:match("%.tidal$")) and fname ~= "All.hs"
    if (ftype == "file" or ftype == nil) and is_pattern_file then
      local stem = fname:gsub("%.%w+$", ""):lower()
      local fh = io.open(src.dir .. "/" .. fname, "r")
      if fh then
        local bps = nil
        local pending_comment = nil
        for line in fh:lines() do
          local trimmed = line:match("^%s*(.-)%s*$")
          local found_bps = line:match("^%s*bps%s*=%s*([%d%.]+)")
          if found_bps then
            bps = found_bps
            pending_comment = nil
          elseif trimmed == "" then
            pending_comment = nil
          elseif trimmed:match("^%-%-") then
            local c = trimmed:match("^%-%-%s*(.-)%s*$")
            pending_comment = (c and c ~= "") and c or nil
          else
            local _, end_pos, name, pat = line:find(src.pattern_re)
            if name and pat then
              local rest = line:sub(end_pos + 1)
              local inline_comment = rest:match("%-%-%s*(.-)%s*$")
              local comment = (inline_comment and inline_comment ~= "" and inline_comment) or pending_comment
              local trig = (src.prefix or "") .. stem .. "-" .. name:lower()
              local quoted = '"' .. pat .. '"'
              local meta
              if bps and comment then
                meta = string.format("bps: %s, %s", bps, comment)
              elseif bps then
                meta = string.format("bps: %s", bps)
              elseif comment then
                meta = comment
              else
                meta = src.label
              end
              local desc = string.format("%s (%s)", quoted, meta)

              table.insert(
                snippets,
                s({ trig = trig, name = trig, dscr = desc }, {
                  d(1, function()
                    return sn(nil, { t(in_quotes() and pat or quoted) })
                  end),
                })
              )
            end
            pending_comment = nil
          end
        end
        fh:close()
      end
    end
  end
end

for _, src in ipairs(sources) do
  load_source(src)
end

return snippets
