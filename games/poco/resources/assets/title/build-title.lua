-- Paints title.aseprite, the title picture (256x240), in layers, and title.png, all of them together.
-- It's in the NES's colors from the start: the sky, which every 16x16 block can use, and one of the four
-- palettes of three in title.edn for each block. Then, in games/poco, clojure -T:build title turns
-- title.png into tiles, and says where a block has colors that don't go together, or there are too many tiles.
--
-- The drawing can be changed by hand in title.aseprite instead: export it over title.png, and don't run this
-- again. In games/poco:
--
--   aseprite -b --script-param dir=resources/assets/title --script resources/assets/title/build-title.lua

local dir = app.params.dir or "."
local W, H = 256, 240
local pc = app.pixelColor
local function rgb(r, g, b) return pc.rgba(r, g, b, 255) end
local floor, min, max, abs, sin, pi = math.floor, math.min, math.max, math.abs, math.sin, math.pi

-- (the numbers are the NES's; the colors are cartridj.palette/rgb-palette-aseprite's)
local SKY    = rgb(97, 162, 255)    -- $21
local NAVY   = rgb(48, 81, 130)     -- $0C  the dark of all four palettes, so that things can meet in it
local WHITE  = rgb(255, 255, 255)   -- $30
local BLUE   = rgb(65, 97, 251)     -- $11
local YELLOW = rgb(235, 211, 32)    -- $28
local RED    = rgb(227, 81, 0)      -- $16
local LIGHT  = rgb(154, 235, 0)     -- $29
local GREEN  = rgb(73, 170, 16)     -- $1A
local CREAM  = rgb(255, 219, 162)   -- $37

local sprite = Sprite(W, H, ColorMode.RGB)
local first = true
local function layer(name, paint)
  local l = first and sprite.layers[1] or sprite:newLayer()
  first = false
  l.name = name
  local im = Image(W, H, ColorMode.RGB)
  local function put(x, y, c) if x >= 0 and y >= 0 and x < W and y < H then im:drawPixel(floor(x), floor(y), c) end end
  local function box(x, y, w, h, c) for j = y, y + h - 1 do for i = x, x + w - 1 do put(i, j, c) end end end
  paint(put, box)
  sprite:newCel(l, 1, im, Point(0, 0))
end

layer("sky", function(put, box) box(0, 0, W, H, SKY) end)

-- ---------------------------------------------------------------------------
-- The mountains: snow on the side the sun's on (the left), blue in the shade, and a dark forest at their feet.
-- They repeat every 128 pixels, which saves tiles.

layer("mountains", function(put)
  -- each is where the peak is, how far down it has snow, and it's drawn over the ones before it. The slopes
  -- are all 45 degrees or half that, and the shady side is plain, so many of the tiles are the same
  local peaks = { { 104, 112, 9 }, { 40, 112, 9 }, { 72, 104, 17 }, { 8, 96, 17 } }
  local ragged = { 0, 2, 4, 2, 0, 3, 5, 2 }
  for _, p in ipairs(peaks) do for _, o in ipairs { -128, 0, 128, 256 } do
    local px, py, snow = p[1] + o, p[2], p[3]
    for y = py, 143 do
      local down = y - py
      local ridge = ({ 0, 1, 2, 3, 3, 2, 1, 0 })[(down % 8) + 1] + floor(down / 8)
      for d = -down, down do
        local x = px + d
        local line = snow + ragged[(x % 8) + 1]
        local c = BLUE
        if d < ridge and (down < line or (down < line + 7 and (x + y) % 8 < 2)) then c = WHITE
        elseif d == -down or d == down then c = NAVY
        elseif d >= ridge and d < ridge + 3 and down > 6 and y % 2 == 0 then c = NAVY end
        put(x, y, c)
      end
    end
  end end
  for x = 0, W - 1 do
    local u = x % 32
    local top = 137 + floor(1.5 * sin(2 * pi * u / 32) + 0.5) + ({ 2, 1, 0, 1 })[floor(u / 2) % 4 + 1]
    for y = top, 143 do put(x, y, NAVY) end
  end
end)

-- ---------------------------------------------------------------------------
-- Clouds: round on top and flat underneath

layer("clouds", function(put)
  local function cloud(x0, y0, puffs)
    for _, p in ipairs(puffs) do
      for y = -p[3], p[3] do for x = -p[3], p[3] do
        if x * x + y * y <= p[3] * p[3] + 1 and p[2] + y <= 0 then put(x0 + p[1] + x, y0 + p[2] + y, WHITE) end
      end end
    end
  end
  for _, x in ipairs { 8, 176 } do cloud(x, 14, { { 6, 0, 3 }, { 13, -1, 6 }, { 22, -3, 6 }, { 31, 0, 5 }, { 38, 0, 3 } }) end
end)

-- ---------------------------------------------------------------------------
-- The rolling hills behind the houses, covered in trees

layer("hills", function(put)
  local steps = { 148, 148, 146, 146, 148, 148, 146, 146 }
  for x = 0, W - 1 do
    local u = x % 64
    local crest = steps[floor(u / 8) + 1]
    local bump = ({ 2, 1, 0, 0, 0, 0, 1, 2 })[(u % 8) + 1]
    for y = 144, 207 do
      if y < crest + bump then put(x, y, NAVY)
      else
        -- round treetops, in rows
        local row = floor((y - 144) / 8)
        local a, b = (u + row * 4) % 8, (y - 144) % 8
        local c = GREEN
        if b == 0 and (a < 2 or a > 5) then c = NAVY
        elseif b == 1 and (a == 0 or a == 7) then c = NAVY
        elseif b <= 2 and a >= 2 and a <= 4 then c = LIGHT
        elseif b >= 6 and (a + b) % 2 == 0 then c = NAVY end
        if y <= crest + bump + 1 then c = LIGHT end
        put(x, y, c)
      end
    end
  end
end)

-- ---------------------------------------------------------------------------
-- The street

local function window(box, x, y, w, h, frame)
  box(x, y, w, h, frame) box(x + 1, y + 1, w - 2, h - 2, NAVY)
  box(x + floor(w / 2), y + 1, 1, h - 2, frame)
  box(x + 2, y + 2, 1, 2, frame)
end

-- a house seen from its long side: the roof goes right across, and the ends of it are square
local function bungalow(put, box, x, y, w, roof, wall)
  box(x, y, w, 16, roof)
  box(x, y, w, 1, NAVY)
  for j = 4, 12, 4 do for i = 0, w - 1 do if (i + j) % 8 < 6 then put(x + i, y + j, NAVY) end end end
  box(x, y + 15, w, 2, NAVY)
  box(x, y + 17, w, 15, wall)
  box(x, y + 17, 1, 15, NAVY) box(x + w - 1, y + 17, 1, 15, NAVY)
  box(x + 1, y + 27, w - 2, 1, roof)
end

-- and one with the point of its roof to the street; what's round the point is trees, in the dark
local function gabled(put, box, x, y, w, h, roof, wall)
  box(x, y, w, h, NAVY)
  local half = w / 2
  for j = 0, half * 0.75 do
    local r = j / 0.75
    for i = 0, w - 1 do
      local d = abs(i + 0.5 - half)
      if d <= r then put(x + i, y + 1 + j, d > r - 6 and roof or wall) end
    end
  end
  local eaves = y + 2 + floor(half * 0.75)
  box(x, eaves - 1, w, 1, NAVY)
  box(x + 2, eaves, w - 4, y + h - eaves, wall)
end

local function door(box, x, y, c, knob) box(x, y, 8, 13, NAVY) box(x + 1, y + 1, 6, 12, c) box(x + 5, y + 7, 1, 2, knob) end

local function round_tree(put, x, y)   -- 16 wide, 48 high
  for j = 0, 31 do for i = 0, 15 do
    local dx, dy = (i - 7.5) / 8, (j - 15.5) / 16
    local r = dx * dx + dy * dy
    local c = NAVY
    if r <= 1 then
      c = GREEN
      if dx + dy < -0.55 and (i + j) % 3 ~= 0 then c = LIGHT end
      if dx + dy > 0.5 and (i + j) % 2 == 0 then c = NAVY end
      if r > 0.9 then c = NAVY end
    end
    put(x + i, y + j, c)
  end end
end

local function fir(put, x, y)          -- 16 wide, 32 high
  for j = 0, 31 do
    local tier = j % 10
    local w = min(8, 1 + floor(j / 10) * 1.6 + tier * 0.55)
    for i = 0, 15 do
      local d = i - 7.5
      local c = NAVY
      if abs(d) <= w and j < 30 then c = (d < -w / 3 and tier > 1) and LIGHT or GREEN if tier >= 8 and (i % 2 == 0) then c = NAVY end end
      put(x + i, y + j, c)
    end
  end
end

layer("houses", function(put, box)
  -- a red roof, its point to the street
  gabled(put, box, 16, 160, 48, 32, RED, CREAM)
  box(36, 168, 8, 8, NAVY) box(37, 169, 6, 6, CREAM) box(38, 170, 4, 4, NAVY)
  window(box, 26, 181, 12, 9, RED) door(box, 48, 179, RED, CREAM)
  -- white, with a blue roof, and a garage
  bungalow(put, box, 80, 160, 64, BLUE, WHITE)
  window(box, 81, 180, 14, 9, BLUE) door(box, 104, 179, BLUE, WHITE)
  box(112, 179, 24, 13, NAVY) box(113, 180, 22, 12, WHITE)
  for j = 183, 189, 3 do box(113, j, 22, 1, BLUE) end
  -- a tall one
  gabled(put, box, 160, 144, 48, 48, RED, CREAM)
  window(box, 170, 165, 12, 9, RED) window(box, 186, 165, 12, 9, RED)
  box(162, 178, 44, 1, NAVY)
  window(box, 170, 181, 12, 9, RED) door(box, 192, 179, RED, CREAM)
  -- and one that goes off the edge
  bungalow(put, box, 224, 160, 32, BLUE, WHITE)
  window(box, 225, 180, 14, 9, BLUE) door(box, 248, 179, BLUE, WHITE)
end)

layer("trees", function(put)
  fir(put, 0, 160) round_tree(put, 64, 160) fir(put, 144, 160) round_tree(put, 208, 160)
end)

layer("lawns", function(put, box)
  box(0, 192, W, 16, LIGHT)
  for x = 0, W - 1 do
    if x % 4 < 2 then put(x, 192, GREEN) end
    put(x, 206, (x % 2 == 0) and GREEN or LIGHT) put(x, 207, GREEN)
  end
  for x = 0, W - 1, 16 do
    for _, t in ipairs { { 2, 197 }, { 11, 202 } } do put(x + t[1], t[2], GREEN) put(x + t[1] + 2, t[2], GREEN) put(x + t[1] + 1, t[2] + 1, GREEN) end
  end
end)

layer("street", function(put, box)
  box(0, 208, W, 8, CREAM)
  for x = 15, W - 1, 16 do box(x, 208, 1, 4, RED) end
  box(0, 212, W, 2, RED)
  box(0, 214, W, 26, NAVY)
  for x = 0, W - 1, 32 do box(x + 8, 234, 16, 2, CREAM) end
end)

-- ---------------------------------------------------------------------------
-- The words

local function lettering(put, inside, x0, y0, x1, y1, deep)
  local face, all = {}, {}
  local function key(x, y) return y * 512 + x end
  for y = y0, y1 do for x = x0, x1 do if inside(x + 0.5, y + 0.5) then
    face[key(x, y)] = true
    for d = 0, deep do all[key(x + d, y + d)] = true end
  end end end
  local edge = {}
  for k in pairs(all) do
    local x, y = k % 512, floor(k / 512)
    for j = -2, 2 do for i = -2, 2 do if i * i + j * j <= 5 then edge[key(x + i, y + j)] = true end end end
  end
  for k in pairs(edge) do put(k % 512, floor(k / 512), NAVY) end
  for k in pairs(all) do put(k % 512, floor(k / 512), RED) end
  -- a dark line between the front of each letter and its side
  for k in pairs(face) do local x, y = k % 512, floor(k / 512)
    if not face[key(x + 1, y + 1)] then put(x + 1, y + 1, NAVY) end
  end
  for k in pairs(face) do put(k % 512, floor(k / 512), YELLOW) end
end

layer("PoCo", function(put)
  local BASE, SLANT, THICK = 84, 0.14, 15
  -- how far out a point is in an oval that's a little square: 1 is the edge
  local function oval(x, y, cx, cy, rx, ry) return (abs(x - cx) / rx) ^ 2.5 + (abs(y - cy) / ry) ^ 2.5 end
  local function ring(x, y, l, t, w, h, thick)
    local cx, cy = l + w / 2, t + h / 2
    return oval(x, y, cx, cy, w / 2, h / 2) <= 1 and oval(x, y, cx, cy, w / 2 - thick, h / 2 - thick * 0.74) > 1
  end
  local function slanted(f) return function(x, y) return f(x - (BASE - y) * SLANT, y) end end
  local P = slanted(function(x, y)
    if y < 34 or y > BASE then return false end
    local l = 20
    return (x >= l and x <= l + THICK) or (x >= l and x <= l + 24 and (y < 45 or (y > 56 and y < 67))) or (x > l + 22 and ring(x, y, l, 34, 48, 33, THICK))
  end)
  local function o(l) return slanted(function(x, y) return ring(x, y, l, 47, 44, 37.5, THICK - 1) end) end
  local C = slanted(function(x, y)
    return ring(x, y, 129, 33, 52, 51.5, THICK + 1) and not (x > 157 and abs(y - 58.5) < 8.5)
  end)
  lettering(put, P, 14, 30, 98, 90, 5)
  lettering(put, o(77), 68, 30, 134, 90, 5)
  lettering(put, C, 120, 30, 198, 90, 5)
  lettering(put, o(189), 180, 30, 246, 90, 5)
end)

layer("THE LEGEND OF", function(put)
  local font = {
    T = { "###########", "###########", "#...###...#", "....###....", "....###....", "....###....", "....###....", "....###....", "....###....", "....###....", "...#####...", "...#####..." },
    H = { "####...####", "####...####", ".###...###.", ".###...###.", ".###...###.", ".#########.", ".#########.", ".###...###.", ".###...###.", ".###...###.", "####...####", "####...####" },
    E = { "###########", "###########", ".###.....##", ".###......#", ".###..#....", ".######....", ".######....", ".###..#....", ".###......#", ".###.....##", "###########", "###########" },
    L = { "#####......", "#####......", ".###.......", ".###.......", ".###.......", ".###.......", ".###.......", ".###.......", ".###......#", ".###.....##", "###########", "###########" },
    G = { "...#######.", "..########.", ".###.....#.", "###........", "###........", "###........", "###..######", "###..######", "###.....###", ".###....###", "..#########", "...######.#" },
    N = { "####...####", "#####..####", ".####...##.", ".#####..##.", ".######.##.", ".##.######.", ".##..#####.", ".##...####.", ".##....###.", ".##....###.", "####....##.", "####....##." },
    D = { "########...", "#########..", ".###...###.", ".###....###", ".###....###", ".###....###", ".###....###", ".###....###", ".###....###", ".###...###.", "#########..", "########..." },
    O = { "...#####...", "..#######..", ".###...###.", "###.....###", "###.....###", "###.....###", "###.....###", "###.....###", "###.....###", ".###...###.", "..#######..", "...#####..." },
    F = { "###########", "###########", ".###.....##", ".###......#", ".###..#....", ".######....", ".######....", ".###..#....", ".###.......", ".###.......", "#####......", "#####......" },
  }
  local x = 32
  local words = "THE LEGEND OF"
  for n = 1, #words do
    local ch = words:sub(n, n)
    if ch == " " then x = x + 8 else
      for pass = 1, 2 do for j, row in ipairs(font[ch]) do for i = 1, #row do if row:sub(i, i) == "#" then
        if pass == 1 then for b = -1, 2 do for a = -1, 2 do put(x + 1 + i + a, 17 + j + b, NAVY) end end
        else put(x + 1 + i, 17 + j, WHITE) end
      end end end end
      x = x + 16
    end
  end
end)

sprite:saveAs(dir .. "/title.aseprite")
sprite:saveCopyAs(dir .. "/title.png")

-- a rough count, and blocks that no palette has the colors of
local flat = Image(W, H, ColorMode.RGB)
flat:drawSprite(sprite, 1)
local sets = { { YELLOW, RED, NAVY }, { WHITE, BLUE, NAVY }, { LIGHT, GREEN, NAVY }, { CREAM, RED, NAVY } }
local seen, count, rows = {}, 0, {}
for r = 0, 14 do local line = "" for c = 0, 15 do
  local used, found = {}, nil
  for y = r * 16, r * 16 + 15 do for x = c * 16, c * 16 + 15 do used[flat:getPixel(x, y)] = true end end
  for n, set in ipairs(sets) do
    local left = {} for k in pairs(used) do left[k] = true end
    left[SKY] = nil for _, k in ipairs(set) do left[k] = nil end
    if next(left) == nil then found = n break end
  end
  if not found then print("block " .. c .. "," .. r .. " has colors of more than one palette") end
  line = line .. (found or "X")
  for t = 0, 3 do
    local s = {}
    for y = 0, 7 do for x = 0, 7 do
      local p, d = flat:getPixel(c * 16 + (t % 2) * 8 + x, r * 16 + floor(t / 2) * 8 + y), 0
      for i, k in ipairs(sets[found or 1]) do if k == p then d = i end end
      s[#s + 1] = d
    end end
    local k = table.concat(s)
    if not seen[k] then seen[k] = true count = count + 1 rows[r] = (rows[r] or 0) + 1 end
  end
end print(line .. "  " .. (rows[r] or 0) .. " new tiles") end
print(count .. " tiles")
