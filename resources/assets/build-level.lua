-- Builds level.aseprite from level.txt (the map) and forest.aseprite (the tiles).
-- level.aseprite is overwritten every time: edit the map or the tiles, not it.
--
--   aseprite -b --script-param dir=resources/assets --script resources/assets/build-level.lua
--
-- or, with --script-param map=climb before the --script, climb.aseprite from climb.txt (and the same for hollow).
--
-- The rooftops have tiles of their own: map=chase, and sheet=roofs for roofs.aseprite and roofs.txt.
--
-- Each character of the map is one 16x16 block, named in forest.txt.
-- See-through pixels show the backdrop. Nothing is saved if a block's colors
-- don't fit one of its palettes, or there are over 256 different 8x8 tiles.

local dir = app.params.dir or "."
local map = app.params.map or "level"
local name = app.params.sheet or "forest"

-- forest.txt says what's on the sheet and what colors there are
local sheet, palettes, things, backdrop = {}, {}, "", nil
for line in io.lines(dir .. "/" .. name .. ".txt") do
  local words = {}
  if line:sub(1, 1) ~= ";" then for w in line:gmatch("%S+") do words[#words + 1] = w end end
  if words[1] == "sheet" then sheet[#sheet + 1] = words[2]
  elseif words[1] == "backdrop" then backdrop = words[2]
  elseif words[1] == "things" then things = words[2]
  elseif words[1] == "palette" then
    palettes[#palettes + 1] = { name = words[2], words[3], words[4], words[5] }
  end
end

local pc = app.pixelColor
local function rgb(h)
  return pc.rgba(tonumber(h:sub(1, 2), 16), tonumber(h:sub(3, 4), 16), tonumber(h:sub(5, 6), 16), 255)
end
local back = rgb(backdrop)

local source = app.open(dir .. "/" .. name .. ".aseprite")
assert(source, "can't open " .. dir .. "/" .. name .. ".aseprite")
local art = Image(source.width, source.height, ColorMode.RGB)
art:drawSprite(source, 1)

local problems = {}
local function problem(...) problems[#problems + 1] = string.format(...) end

local rows = {}
for line in io.lines(dir .. "/" .. map .. ".txt") do
  line = line:gsub("\r$", "")
  if line ~= "" then rows[#rows + 1] = line end
end
assert(#rows > 0, map .. ".txt is empty")
for r, row in ipairs(rows) do
  if #row ~= #rows[1] then problem("row %d is %d blocks wide, not %d", r, #row, #rows[1]) end
end

-- Cut out the blocks, and find each one's palette
local blocks = { ["."] = { image = Image(16, 16, ColorMode.RGB), palette = "any" } }
blocks["."].image:clear(back)
-- the player's start, the acorns and the enemies: the game puts them there, with nothing behind them
for i = 1, #things do blocks[things:sub(i, i)] = blocks["."] end
for r, names in ipairs(sheet) do
  for c = 1, #names do
    local name = names:sub(c, c)
    if name ~= "_" then
      local image, used = Image(16, 16, ColorMode.RGB), {}
      for y = 0, 15 do for x = 0, 15 do
        local p = art:getPixel((c - 1) * 16 + x, (r - 1) * 16 + y)
        if pc.rgbaA(p) == 0 then p = back end
        if p ~= back then used[p] = true end
        image:drawPixel(x, y, p)
      end end
      local fits
      for _, pal in ipairs(palettes) do
        local has, ok = {}, true
        for _, h in ipairs(pal) do has[rgb(h)] = true end
        for p in pairs(used) do ok = ok and has[p] end
        if ok and not fits then fits = pal.name end
      end
      if not fits then
        local list = {}
        for p in pairs(used) do
          list[#list + 1] = string.format("#%02X%02X%02X", pc.rgbaR(p), pc.rgbaG(p), pc.rgbaB(p))
        end
        problem("block '%s' (sheet column %d, row %d) fits no palette: %s", name, c, r, table.concat(list, " "))
      end
      blocks[name] = { image = image, palette = fits }
    end
  end
end

local out = Image(#rows[1] * 16, #rows * 16, ColorMode.RGB)
local tiles, count = {}, 0
for r, row in ipairs(rows) do
  for c = 1, #row do
    local name = row:sub(c, c)
    -- what's between two pieces of the great tree's bark has bark behind it
    if #things > 0 and things:find(name, 1, true) then
      local left, right = row:sub(1, c - 1):match("[ltk]$"), row:sub(c + 1):match("^[tkr]")
      if left and right then name = "t" end
    end
    local block = blocks[name]
    if not block then
      problem("unknown block '%s' at column %d, row %d of the map", name, c, r)
    else
      out:drawImage(block.image, Point((c - 1) * 16, (r - 1) * 16))
      for ty = 0, 8, 8 do for tx = 0, 8, 8 do
        local key = {}
        -- a tile is the pattern of its palette's color numbers, not the colors
        local number = { [back] = 0 }
        for _, pal in ipairs(palettes) do
          if pal.name == block.palette then for i, h in ipairs(pal) do number[rgb(h)] = i end end
        end
        for y = 0, 7 do for x = 0, 7 do
          key[#key + 1] = number[block.image:getPixel(tx + x, ty + y)] or "?"
        end end
        key = table.concat(key)
        if not tiles[key] then tiles[key] = true; count = count + 1 end
      end end
    end
  end
end
if count > 256 then problem("%d different 8x8 tiles; there's room for 256", count) end

if #problems > 0 then
  print("Not saved:")
  for _, p in ipairs(problems) do print("  " .. p) end
else
  local s = Sprite(out.width, out.height)
  s.layers[1].name = "background"
  s:newCel(s.layers[1], 1, out, Point(0, 0))
  s.gridBounds = Rectangle(0, 0, 16, 16)
  s:saveAs(dir .. "/" .. map .. ".aseprite")
  print(string.format("%s.aseprite: %dx%d blocks, %d of 256 tiles", map, #rows[1], #rows, count))
end
