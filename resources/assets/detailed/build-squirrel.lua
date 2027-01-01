-- Paints squirrel.aseprite, the detailed squirrel: 96x96, in full color, a layer for each
-- part of him, and tagged poses. Like the raccoon (build-raccoon.lua) it's twice the size he is in the
-- game, and is made into NES art by asset-tools (finish-squirrel.lua says how).
--
--   aseprite -b --script-param dir=resources/assets/detailed --script resources/assets/detailed/build-squirrel.lua
--
-- This overwrites squirrel.aseprite. To touch it up by hand instead, edit that, and don't run this again.

local dir = app.params.dir or "."
local SIZE = 96
local pc = app.pixelColor
local function rgb(h) return pc.rgba(tonumber(h:sub(1, 2), 16), tonumber(h:sub(3, 4), 16), tonumber(h:sub(5, 6), 16), 255) end
local function ramp(s) local r = {} for h in s:gmatch("%x+") do r[#r + 1] = rgb(h) end return r end

-- darkest first
local FUR   = ramp "7A3210 A84A14 CC6A1C E07E26 EE9438 F6AC56"
local TAIL  = ramp "6E2C0E 9A4212 C26018 DC7822 F09A40 FFC47C"
local CREAM = ramp "D8A878 F0CCA0 FBE2C0 FFF2DC FFFFFF"
local PAW   = ramp "B4581A CC6A1C E07E26"
local NUT   = ramp "D8A878 F0CCA0 FBE2C0 FFF2DC"
local SHELL = ramp "B4581A CC6A1C E07E26"
local STAR  = ramp "E8B860 FFE0A0 FFF0C8"
local INK = rgb "0B0A10"
local WHITE = rgb "FFFFFF"

local function inside(x, y) return x >= 0 and y >= 0 and x < SIZE and y < SIZE end
local function plot(im, x, y, c) if inside(x, y) then im:drawPixel(x, y, c) end end

-- a pixel of the small picture, which is four of this one: for what mustn't get lost (his face)
local function plot2(im, x, y, c)
  x, y = math.floor(x / 2) * 2, math.floor(y / 2) * 2
  for dx = 0, 1 do for dy = 0, 1 do plot(im, x + dx, y + dy, c) end end
end
-- and a picture of those, from text, with its top left corner at x, y
local function stamp(im, x, y, rows, colors)
  for j, row in ipairs(rows) do for i = 1, #row do
    local c = colors[row:sub(i, i)]
    if c then plot2(im, x + 2 * (i - 1), y + 2 * (j - 1), c) end
  end end
end

-- a shade for how much a point faces the light (up and to the left), with fur in it
local function shade(r, light, x, y, fur)
  if fur then light = light + (((x * 3 + y * 5) % 7 == 0) and -0.16 or 0) + (((x * 5 - y * 3) % 11 == 0) and 0.12 or 0) end
  local i = math.floor((light + 0.35) / 1.3 * #r) + 1
  return r[math.max(1, math.min(#r, i))]
end

local function ball(im, cx, cy, rx, ry, r, o)
  o = o or {}
  local a = o.turn or 0
  local c, s = math.cos(a), math.sin(a)
  for y = 0, SIZE - 1 do for x = 0, SIZE - 1 do
    local dx, dy = x - cx, y - cy
    local u, v = (dx * c + dy * s) / rx, (-dx * s + dy * c) / ry
    local d = u * u + v * v
    if d <= 1 and (not o.only or o.only(x, y)) then
      local nx, ny, nz = dx / rx, dy / ry, math.sqrt(1 - d)
      plot(im, x, y, shade(r, -0.42 * nx - 0.6 * ny + 0.55 * nz, x, y, o.fur))
    end
  end end
end

local function limb(im, x1, y1, x2, y2, w1, w2, r, tip)
  for i = 0, 24 do
    local t = i / 24
    ball(im, x1 + (x2 - x1) * t, y1 + (y2 - y1) * t, w1 + (w2 - w1) * t, w1 + (w2 - w1) * t, (tip and t > 0.7) and tip or r)
  end
end

local function triangle(im, p, c)
  local function side(a, b, x, y) return (b[1] - a[1]) * (y - a[2]) - (b[2] - a[2]) * (x - a[1]) end
  for y = 0, SIZE - 1 do for x = 0, SIZE - 1 do
    local a, b, d = side(p[1], p[2], x, y), side(p[2], p[3], x, y), side(p[3], p[1], x, y)
    if (a >= 0 and b >= 0 and d >= 0) or (a <= 0 and b <= 0 and d <= 0) then plot(im, x, y, c) end
  end end
end

-- paint a part by itself, put a 2 pixel line around it, and lay it on `onto`
local function part(onto, paint)
  local im = Image(SIZE, SIZE, ColorMode.RGB)
  paint(im)
  local out = Image(im)
  for y = 0, SIZE - 1 do for x = 0, SIZE - 1 do
    if pc.rgbaA(im:getPixel(x, y)) == 0 then
      local near = false
      for dy = -2, 2 do for dx = -2, 2 do
        if dx * dx + dy * dy <= 5 and inside(x + dx, y + dy) and pc.rgbaA(im:getPixel(x + dx, y + dy)) > 0 then near = true end
      end end
      if near then out:drawPixel(x, y, INK) end
    end
  end end
  onto:drawImage(out)
end

-- a bushy tail, along a curve of four points: thin where it starts, fat at the top, with a pale edge outside
local function tail(onto, p, fat)
  part(onto, function(im)
    for y = 0, SIZE - 1 do for x = 0, SIZE - 1 do
      local best, at, bx, by, bw = 9, 0, 0, 0, 1
      for i = 0, 70 do
        local t = i / 70
        local a, b, c, d = (1 - t) ^ 3, 3 * t * (1 - t) ^ 2, 3 * t * t * (1 - t), t ^ 3
        local px = a * p[1] + b * p[3] + c * p[5] + d * p[7]
        local py = a * p[2] + b * p[4] + c * p[6] + d * p[8]
        local w = 5 + (fat or 11) * math.sin(math.pi * math.min(1, t * 0.8 + 0.06))
        local e = ((x - px) ^ 2 + (y - py) ^ 2) / (w * w)
        if e < best then best, at, bx, by, bw = e, t, px, py, w end
      end
      -- tufts all along its edge, pointing to the tip
      local rag = 0.62 + 0.4 * ((at * 9 + math.sqrt(best) * 0.35) % 1)
      if best <= rag then
        local nx, ny = (x - bx) / bw, (y - by) / bw
        plot(im, x, y, shade(TAIL, -0.42 * nx - 0.6 * ny + 0.55 * math.sqrt(math.max(0, 1 - best)), x, y, true))
      end
    end end
    -- the stripe down the middle of it
    for i = 14, 54 do
      local t = i / 70
      local a, b, c, d = (1 - t) ^ 3, 3 * t * (1 - t) ^ 2, 3 * t * t * (1 - t), t ^ 3
      local px = a * p[1] + b * p[3] + c * p[5] + d * p[7]
      local py = a * p[2] + b * p[4] + c * p[6] + d * p[8]
      local w = 1.5 + 4 * math.sin(math.pi * t)
      ball(im, px, py, w, w, { CREAM[2], CREAM[3] })
    end
  end)
end

local function foot(onto, x, y, w)
  part(onto, function(im) ball(im, x, y, w or 11, 4.5, FUR) end)
end

local function thigh(onto, x, y, rx, ry)
  part(onto, function(im) ball(im, x, y, rx, ry, FUR, { fur = true }) end)
end

local function arm(onto, x1, y1, x2, y2)
  part(onto, function(im) limb(im, x1, y1, x2, y2, 5.5, 5, FUR, PAW) end)
end

local function acorn(onto, x, y, k)
  k = k or 1
  part(onto, function(im)
    ball(im, x, y + 2 * k, 6 * k, 6.5 * k, NUT)
    ball(im, x, y - 2.5 * k, 7.5 * k, 4.6 * k, SHELL)
    ball(im, x, y - 7 * k, 1.6, 2.4, SHELL)
    for d = -3, 2 do plot2(im, x + 2 * d, y + 1, INK) end
  end)
end

local function star(im, x, y)
  for d = -4, 4 do local c = math.abs(d) < 2 and STAR[3] or STAR[2]
    for e = -1, 0 do plot(im, x + d, y + e, c) plot(im, x + e, y + d, c) end end
end

local function head(onto, cx, cy, o)
  o = o or {}
  local sx, sy = o.sx or 1, o.sy or 1
  local function X(v) return cx + v * sx end
  local function Y(v) return cy + v * sy end
  for _, side in ipairs { -1, 1 } do          -- tall ears, with tufts
    part(onto, function(im)
      triangle(im, { { X(side * 8 - 2), Y(-12) }, { X(side * 20 - 2), Y(-10) }, { X(side * 18 - 2), Y(-33) } }, FUR[4])
      triangle(im, { { X(side * 11 - 2), Y(-13) }, { X(side * 17 - 2), Y(-12) }, { X(side * 16.5 - 2), Y(-26) } }, CREAM[2])
    end)
  end
  part(onto, function(im)
    ball(im, cx, cy, 24 * sx, 18 * sy, FUR, { fur = true })
    -- fat cheeks, full of acorns; everything's turned a little to the right
    ball(im, X(-6), Y(8), 13 * sx, 10 * sy, CREAM)
    ball(im, X(17), Y(8), 11 * sx, 10 * sy, CREAM)
    ball(im, X(6), Y(6), 9 * sx, 8 * sy, CREAM)
    local ink = { W = WHITE, K = INK, C = CREAM[3], F = FUR[3] }
    if o.dizzy then
      local e = { "K.K", ".K.", "K.K" }
      stamp(im, X(-7) - 3, Y(-3) - 3, e, ink)
      stamp(im, X(15) - 3, Y(-3) - 3, e, ink)
    else
      stamp(im, X(-7) - 5, Y(-5) - 5, { "KK...", ".KKK.", ".KWK.", ".KKK.", ".KKK." }, ink)
      stamp(im, X(15) - 3, Y(-5) - 5, { "...KK", ".KKK.", ".KWK.", ".KKK.", ".KKK." }, ink)
    end
    stamp(im, X(6) - 3, Y(4) - 1, { "KKK", ".K." }, ink)               -- his nose
    if o.dizzy then stamp(im, X(6) - 5, Y(11) - 1, { "KKKKK", ".KKK." }, ink)
    else stamp(im, X(6) - 7, Y(10) - 1, { "K.....K", ".KKKKK.", ".KWKWK.", ".KWKWK.", "..KKK.." }, ink) end   -- two teeth
  end)
end

local function upright(l, o)
  tail(l.tail, { 36, 86, 2, 98, 12, 50, 22, 18 }, 13)
  foot(l.body, 42, 90) foot(l.body, 66, 90)
  part(l.body, function(im)
    ball(im, 54, 70, 18, 20, FUR, { fur = true })
    ball(im, 57, 72, 11, 15, CREAM)
  end)
  thigh(l.body, 39, 80, 10, 10)
  head(l.head, o.x or 58, 38, o)
  for _, a in ipairs(o.arms) do arm(l.arms, a[1], a[2], a[3], a[4]) end
  if o.acorn then acorn(l.arms, o.acorn[1], o.acorn[2], o.acorn[3]) end
end

local folded = { { 42, 62, 52, 70 }, { 70, 62, 62, 70 } }
local poses = {
  { "stand", 300, function(l) upright(l, { arms = folded, acorn = { 57, 69, 1.15 } }) end },
  { "throw", 200, function(l) upright(l, { arms = { { 70, 62, 62, 70 }, { 42, 60, 30, 40 } }, acorn = { 29, 28, 1.25 } }) end },
  { "throw", 200, function(l) upright(l, { arms = { { 42, 62, 50, 72 }, { 70, 60, 88, 58 } } }) end },
  { "run", 110, function(l)          -- gathered up, to leap
      tail(l.tail, { 26, 84, 0, 92, 8, 50, 28, 42 }, 10)
      part(l.body, function(im) ball(im, 42, 74, 26, 17, FUR, { fur = true }) ball(im, 46, 84, 16, 7, CREAM) end)
      thigh(l.body, 28, 79, 13, 11) foot(l.body, 32, 90, 12)
      arm(l.arms, 62, 78, 66, 88)
      head(l.head, 66, 58, {}) end },
  { "run", 110, function(l)          -- stretched out
      tail(l.tail, { 26, 62, 6, 64, 14, 36, 20, 20 }, 10)
      part(l.body, function(im) limb(im, 28, 66, 10, 82, 7, 5, FUR, PAW) end)
      part(l.body, function(im) ball(im, 42, 62, 28, 13, FUR, { fur = true, turn = -0.2 }) ball(im, 46, 69, 17, 5, CREAM, { turn = -0.2 }) end)
      part(l.body, function(im) limb(im, 24, 70, 20, 88, 7, 5, FUR, PAW) end)
      arm(l.arms, 62, 64, 84, 78) arm(l.arms, 56, 68, 72, 84)
      head(l.head, 66, 42, {}) end },
  { "dizzy", 160, function(l) upright(l, { arms = { { 42, 62, 38, 76 }, { 70, 62, 76, 76 } }, dizzy = true, x = 54 })
      star(l.stars, 88, 8) end },
  { "dizzy", 160, function(l) upright(l, { arms = { { 42, 62, 38, 76 }, { 70, 62, 76, 76 } }, dizzy = true, x = 58 })
      star(l.stars, 88, 24) end },
  { "squashed", 300, function(l)
      tail(l.tail, { 30, 88, 4, 92, 2, 76, 16, 70 }, 5)
      part(l.body, function(im) ball(im, 50, 88, 40, 7, FUR, { fur = true }) ball(im, 14, 90, 8, 5, PAW) ball(im, 86, 90, 8, 5, PAW) end)
      head(l.head, 54, 76, { dizzy = true, sx = 1.3, sy = 0.62 }) end },
}

local s = Sprite(SIZE, SIZE, ColorMode.RGB)
local names = { "tail", "body", "head", "arms", "stars" }
local layers = {}
for i, n in ipairs(names) do layers[i] = i == 1 and s.layers[1] or s:newLayer() layers[i].name = n end
for f, p in ipairs(poses) do
  if f > 1 then s:newEmptyFrame(f) end
  s.frames[f].duration = p[2] / 1000
  local l = {}
  for _, n in ipairs(names) do l[n] = Image(SIZE, SIZE, ColorMode.RGB) end
  p[3](l)
  for i, n in ipairs(names) do if not l[n]:isEmpty() then s:newCel(layers[i], f, l[n], Point(0, 0)) end end
end
local i = 1
while i <= #poses do
  local j = i
  while poses[j + 1] and poses[j + 1][1] == poses[i][1] do j = j + 1 end
  s:newTag(i, j).name = poses[i][1]
  i = j + 1
end
s:saveAs(dir .. "/squirrel.aseprite")
print("squirrel.aseprite: " .. #poses .. " poses")
