-- Paints title.aseprite, the detailed title picture: 256x240, in full color, in layers. The
-- big Shroomie in it is a frame of shroomie.aseprite (build-shroomie.lua). To make it into
-- the game's, in libs/asset-tools:
--
--   clojure -X:convert :in '"../../resources/assets/detailed/title.aseprite"' :out '"../../resources/assets/title"' \
--     :palettes '[[0x16 0x27 0x38] [0x05 0x15 0x36] [0x17 0x1A 0x29] [0x0C 0x21 0x30]]' \
--     :choices '{"#0A1A58" :black "#0C2068" :black "#122A78" :black "#EC6070" 0x15 "#F98F92" 0x15 "#B83018" 0x16}' \
--     :vivid 1 :stretch? false :max-tiles 236
--
-- (Its blocks of 16x16 pixels have one palette each, so things with different ones, like the
-- moon and the trees, keep to different blocks.)
-- and again without :max-tiles, with :out '"target/title"', for finish-title.lua, which cleans up.
-- Then clojure -T:build art, in games/shroomie. This is run with
--
--   aseprite -b --script-param dir=resources/assets/detailed --script resources/assets/detailed/build-title.lua

local dir = app.params.dir or "."
local W, H = 256, 240
local pc = app.pixelColor
local function rgb(h) return pc.rgba(tonumber(h:sub(1, 2), 16), tonumber(h:sub(3, 4), 16), tonumber(h:sub(5, 6), 16), 255) end
local function ramp(s) local r = {} for h in s:gmatch("%x+") do r[#r + 1] = rgb(h) end return r end
local floor, min, max, sqrt, sin = math.floor, math.min, math.max, math.sqrt, math.sin

-- from the top of a letter to its bottom, and its side
local GOLD  = ramp "FFF6C8 FFEFA8 FFE38A F9C860 F2A840 EA9030 DE7C24"
local SIDE  = ramp "B83018 9A2414"
local RED   = ramp "F07888 E85870 DB4060 C83054"
local REDSIDE = ramp "9A1E40"
local CREAM = ramp "FFF2E4 FFD8C4"
local MOON  = ramp "FFE8D8 FFDCC8 FFD0BC"
local CRATER = rgb "F0A8A8"
local GRASS = ramp "A8E828 78C820 48A818 2C8420"
local DIRT  = ramp "B0681C 965414 7A4010"
local HILL  = ramp "0C4058 0A3448"
local STAR  = ramp "FFFFFF 70B0D8"
local NIGHT = ramp "0A1A58 0C2068 122A78"   -- (all of it the backdrop, in the game)

local function plot(im, x, y, c) if x >= 0 and y >= 0 and x < W and y < H then im:drawPixel(floor(x), floor(y), c) end end
local function dither(x, y) return ((x + 2 * (y % 2)) % 4) / 4 - 0.375 end
local function pick(r, t, x, y) return r[max(1, min(#r, floor(t * #r + (x and dither(x, y) or 0)) + 1))] end

-- (each star's in the middle of an 8x8 tile, so they only take two)
local function sky(im)
  for y = 0, H - 1 do for x = 0, W - 1 do plot(im, x, y, pick(NIGHT, y / 220, x, y)) end end
  for _, s in ipairs { { 20, 84, 1 }, { 236, 92, 1 }, { 12, 140 }, { 140, 132, 1 }, { 156, 164 }, { 244, 108 }, { 4, 108 }, { 172, 148, 1 }, { 100, 4 }, { 196, 4, 1 }, { 36, 4 }, { 132, 156 }, { 180, 124 } } do
    local x, y = s[1], s[2]
    plot(im, x, y, STAR[1])
    if s[3] then for _, d in ipairs { { 1, 0 }, { -1, 0 }, { 0, 1 }, { 0, -1 } } do plot(im, x + d[1], y + d[2], STAR[1]) plot(im, x + 2 * d[1], y + 2 * d[2], STAR[2]) end end
  end
end

local function moon(im)
  local cx, cy, r = 72, 127.5, 47.3
  for y = 80, 175 do for x = 24, 119 do
    local d = sqrt((x - cx) ^ 2 + (y - cy) ^ 2)
    if d <= r then plot(im, x, y, pick(MOON, d / r * 0.9, x, y)) end
  end end
  for _, c in ipairs { { 34, 146, 5 }, { 42, 159, 3 }, { 111, 142, 4 }, { 105, 157, 3 }, { 30, 128, 2 } } do
    for y = -c[3], c[3] do for x = -c[3], c[3] do if x * x + y * y * 1.4 <= c[3] * c[3] and sqrt((c[1] + x - cx) ^ 2 + (c[2] + y - cy) ^ 2) < r - 3 then plot(im, c[1] + x, c[2] + y, CRATER) end end end
  end
end

-- far off trees, all one color
local function hills(im)
  for x = 0, W - 1 do
    local p = x % 64
    local top = 183 - 3 * sin(p / 64 * 2 * math.pi) - math.abs(4 * sin(p / 16 * math.pi))
    for y = floor(top), 195 do plot(im, x, y, pick(HILL, (y - top) / 20, x, y)) end
  end
end

local function ground(im)
  local function top(x) return x >= 192 and 160 or 192 end
  for x = 0, W - 1 do
    local t, p = top(x), x % 32
    local depth = 5 + floor(2.5 * sin(p / 32 * 4 * math.pi) + 1.5 * sin(p / 32 * 10 * math.pi) + 0.5)
    for y = t, H - 1 do
      local d = y - t
      local c
      if d < 2 then c = GRASS[1] elseif d < depth then c = GRASS[2] elseif d < depth + 2 then c = GRASS[4]
      else
        local q = (y % 16)
        local pebble = (p >= 6 and p <= 9 and q >= 9 and q <= 11) or (p >= 21 and p <= 23 and q >= 2 and q <= 3) or (p == 15 and q == 13)
        c = pebble and GRASS[4] or DIRT[1]
      end
      if x >= 192 and x < 194 and d >= 4 then c = GRASS[4] end
      plot(im, x, y, c)
    end
  end
end

-- the letters: lines through these points, as if with a thick round pen
local letters = {
  S = { { { 17, 6 }, { 14, 2 }, { 8, 0 }, { 3, 2 }, { 0, 7 }, { 1, 13 }, { 6, 17 }, { 11, 20 }, { 16, 24 }, { 17, 30 }, { 14, 36 }, { 8, 38 }, { 3, 36 }, { 0, 32 } } },
  H = { { { 0, 0 }, { 0, 38 } }, { { 17, 0 }, { 17, 38 } }, { { 0, 19 }, { 17, 19 } } },
  R = { { { 0, 38 }, { 0, 0 }, { 9, 0 }, { 15, 3 }, { 17, 9 }, { 15, 16 }, { 9, 19 }, { 0, 19 } }, { { 8, 19 }, { 17, 38 } } },
  M = { { { 0, 38 }, { 0, 0 }, { 10, 20 }, { 20, 0 }, { 20, 38 } } },
  I = { { { 0, 0 }, { 0, 38 } } },
  E = { { { 15, 0 }, { 0, 0 }, { 0, 38 }, { 15, 38 } }, { { 0, 19 }, { 12, 19 } } },
}
local PEN = 6
local function distance(letter, x, y)
  if letter == "O" then                          -- a ring, 31 wide
    local u, v = (x - 9) / 9, (y - 19) / 19
    local best = 99
    for i = 0, 40 do local a = i / 40 * 2 * math.pi best = min(best, sqrt((x - 9 - 9 * math.cos(a)) ^ 2 + (y - 19 - 19 * sin(a)) ^ 2)) end
    return best
  end
  local best = 99
  for _, line in ipairs(letters[letter]) do for i = 1, #line - 1 do
    local a, b = line[i], line[i + 1]
    local dx, dy = b[1] - a[1], b[2] - a[2]
    local t = max(0, min(1, ((x - a[1]) * dx + (y - a[2]) * dy) / (dx * dx + dy * dy)))
    best = min(best, sqrt((x - a[1] - t * dx) ^ 2 + (y - a[2] - t * dy) ^ 2))
  end end
  return best
end

local function logo(im)
  for _, l in ipairs { { "S", 18, 4 }, { "H", 50, 0 }, { "R", 84, 4 }, { "O", 121, 0 }, { "O", 153, 0 }, { "M", 185, 4 }, { "I", 219, 0 }, { "E", 233, 4 } } do
    local x0, y0 = l[2] - 3, l[3] + 20
    local red = l[1] == "O"
    local spots = { { 1, 6, 3.6 }, { 18, 13, 4.2 }, { 0, 25, 4.2 }, { 15, 35, 3.6 } }
    for y = -12, 56 do for x = -12, 34 do
      local d = distance(l[1], x, y)
      local c
      if d <= PEN then
        if red then
          c = pick(RED, (y + 6) / 50)
          for _, s in ipairs(spots) do if (x - s[1]) ^ 2 + (y - s[2]) ^ 2 <= s[3] ^ 2 then c = CREAM[1] end end
        else c = pick(GOLD, (y0 + y - 16 + 0.01) / 56) end   -- (so that the bands change where tiles do)
        -- shine along the upper left. (Not on the gold ones: it takes tiles that the rest needs)
        if red and d > PEN - 2.6 and d < PEN - 0.9 and distance(l[1], x - 1, y - 1.5) > d + 0.9 then c = CREAM[1] end
      else
        for s = 1, 5 do if distance(l[1], x, y - s) <= PEN then c = red and REDSIDE[1] or SIDE[1] break end end
        if not c then
          local near = d <= PEN + 2.2
          for s = 1, 5 do near = near or distance(l[1], x, y - s) <= PEN + 2 end
          if near then c = NIGHT[1] end
        end
      end
      if c then plot(im, x0 + x, y0 + y, c) end
    end end
  end
end

local s = Sprite(W, H, ColorMode.RGB)
local hero = app.open(dir .. "/shroomie.aseprite")
local frame
for _, t in ipairs(hero.tags) do if t.name == "title" then frame = t.fromFrame.frameNumber end end
app.activeSprite = s
for i, l in ipairs { { "sky", sky }, { "moon", moon }, { "far trees", hills }, { "ground", ground }, { "logo", logo },
  { "shroomie", function(im) local x = Image(96, 96) x:drawSprite(hero, frame) im:drawImage(x, Point(24, 80)) end } } do
  local layer = i == 1 and s.layers[1] or s:newLayer()
  layer.name = l[1]
  local im = Image(W, H, ColorMode.RGB)
  l[2](im)
  s:newCel(layer, 1, im, Point(0, 0))
end
s:saveAs(dir .. "/title.aseprite")
s:saveCopyAs((app.params.out or dir) .. "/title-detailed.png")
