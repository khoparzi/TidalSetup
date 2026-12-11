-- Dynamically generates LuaSnip snippets from tidal-drum-patterns (.hs)

local ls = require("luasnip")
local s = ls.snippet
local t = ls.text_node
local d = ls.dynamic_node
local sn = ls.snippet_node

local uv = vim.uv or vim.loop
local drum_dir = vim.fn.expand("~/Dev/tidal-drum-patterns/Sound/Tidal/Drum")
local snippets = {}

--- Return true when the cursor sits inside an odd number of double quotes on the current line.
local function in_quotes()
  local col = vim.api.nvim_win_get_cursor(0)[2]
  local before = vim.api.nvim_get_current_line():sub(1, col)
  local _, count = before:gsub('"', "")
  return count % 2 == 1
end

local handle = uv.fs_scandir(drum_dir)
if handle then
  while true do
    local fname, ftype = uv.fs_scandir_next(handle)
    if not fname then
      break
    end

    if (ftype == "file" or ftype == nil) and fname:match("%.hs$") and fname ~= "All.hs" then
      local stem = fname:gsub("%.hs$", ""):lower()
      local fh = io.open(drum_dir .. "/" .. fname, "r")
      if fh then
        local bps = nil
        for line in fh:lines() do
          local found_bps = line:match("^%s*bps%s*=%s*([%d%.]+)")
          if found_bps then
            bps = found_bps
          end

          local inst, pat = line:match('^%s*([%w_]+)%s*=%s*"(.-)"%s*::%s*Pattern%s+Bool')
          if inst and pat then
            local trig = stem .. "-" .. inst:lower()
            local quoted = '"' .. pat .. '"'
            local desc = bps and string.format("%s (bps: %s)", quoted, bps) or quoted

            table.insert(
              snippets,
              s({ trig = trig, name = trig, dscr = desc }, {
                d(1, function()
                  return sn(nil, { t(in_quotes() and pat or quoted) })
                end),
              })
            )
          end
        end
        fh:close()
      end
    end
  end
end

return snippets
