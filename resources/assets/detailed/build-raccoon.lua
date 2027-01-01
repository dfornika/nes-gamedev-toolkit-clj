-- Paints raccoon.aseprite, the detailed raccoon: 96x96, in full color, a layer for each
-- part of him, and tagged poses. It's twice the size he is in the game, and is made into
-- NES art by asset-tools (see shroomie.import).
--
--   aseprite -b --script-param dir=resources/assets/detailed --script resources/assets/detailed/build-raccoon.lua
--
-- This overwrites raccoon.aseprite. To touch it up by hand instead, edit that, and don't run this again.

local dir = app.params.dir or "."
local SIZE = 96
local pc = app.pixelColor
local function rgb(h) return pc.rgba(tonumber(h:sub(1, 2), 16), tonumber(h:sub(3, 4), 16), tonumber(h:sub(5, 6), 16), 255) end
local function ramp(s) local r = {} for h in s:gmatch("%x+") do r[#r + 1] = rgb(h) end return r end

-- darkest first
local FUR   = ramp "24222C 4A4854 62606C 777580 8A8893 9D9BA5"
local WHITE = ramp "8F8B8C C9C4C2 E6E2DE F7F5F1 FFFFFF"
local MASK  = ramp "08070C 100E16 191720 23212B"
local RED   = ramp "7A1426 B4233D D43A55 DE4A64 EE7C86"
local NUT   = ramp "5A3208 8A4E10 B06A1C C98436"
local SHELL = ramp "3F2206 5E3409 74430E"
local STAR  = ramp "E8B860 FFE0A0 FFF0C8"
local PINK  = ramp "B4506A E58A98"
local INK = rgb "0B0A10"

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

-- along a curve. Each pixel's ring is that of the nearest point on it, so that they're crisp
local function tail(onto, x1, y1, x2, y2, x3, y3)
  part(onto, function(im)
    for y = 0, SIZE - 1 do for x = 0, SIZE - 1 do
      local best, at, bx, by, bw = 9, 0, 0, 0, 1
      for i = 0, 60 do
        local t = i / 60
        local a, b, c = (1 - t) ^ 2, 2 * t * (1 - t), t * t
        local px, py = a * x1 + b * x2 + c * x3, a * y1 + b * y2 + c * y3
        local w = 7 + 5 * math.sin(math.pi * math.min(1, t * 0.8 + 0.12))
        local d = ((x - px) ^ 2 + (y - py) ^ 2) / (w * w)
        if d < best then best, at, bx, by, bw = d, t, px, py, w end
      end
      if best <= 1 then
        local nx, ny = (x - bx) / bw, (y - by) / bw
        local dark = math.floor((1 - at) * 7.5 + 0.9) % 2 == 0
        plot(im, x, y, shade(dark and MASK or (at > 0.3 and WHITE or FUR), -0.42 * nx - 0.6 * ny + 0.55 * math.sqrt(1 - best), x, y, false))
      end
    end end
  end)
end

local function leg(onto, x1, y1, x2, y2, w)
  part(onto, function(im)
    limb(im, x1, y1, x2, y2, w or 8, 6, FUR)
    ball(im, x2 + 3, y2, 9, 4.5, MASK)
  end)
end

local function arm(onto, x1, y1, x2, y2)
  part(onto, function(im) limb(im, x1, y1, x2, y2, 6.5, 6, FUR, MASK) end)
end

local function acorn(onto, x, y)
  part(onto, function(im)
    ball(im, x, y + 1, 4.6, 5, NUT)
    ball(im, x, y - 2, 5.6, 3.6, SHELL)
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
  for _, side in ipairs { -1, 1 } do
    part(onto, function(im)
      ball(im, X(side * 19), Y(-18), 9 * sx, 10 * sy, FUR)
      ball(im, X(side * 19 + 1), Y(-17), 5 * sx, 6 * sy, WHITE)
    end)
  end
  part(onto, function(im)
    ball(im, cx, cy, 29 * sx, 21 * sy, FUR, { fur = true })
    for _, side in ipairs { -1, 1 } do          -- tufts of white fur at his cheeks
      triangle(im, { { X(side * 22), Y(0) }, { X(side * 33), Y(9) }, { X(side * 18), Y(13) } }, WHITE[4])
      triangle(im, { { X(side * 20), Y(6) }, { X(side * 29), Y(16) }, { X(side * 12), Y(16) } }, WHITE[3])
    end
    -- everything else is turned a little to the right
    for _, side in ipairs { -1, 1 } do
      ball(im, X(4 + side * 13), Y(-7), 11 * sx, 5.5 * sy, WHITE, { turn = side * 0.22 })
      ball(im, X(4 + side * 13), Y(1), 12.5 * sx, 8 * sy, MASK, { turn = side * 0.35 })
    end
    ball(im, X(4), Y(0), 8 * sx, 4 * sy, MASK)
    ball(im, X(5), Y(-15), 3 * sx, 7 * sy, MASK)   -- the stripe on his forehead
    ball(im, X(6), Y(11), 15 * sx, 9 * sy, WHITE)
    ball(im, X(8), Y(6), 5 * sx, 3.6 * sy, MASK)
    plot(im, math.floor(X(6)), math.floor(Y(5)), WHITE[3])
    local ink = { W = WHITE[5], K = INK, P = PINK[2] }
    local eyes = o.dizzy and { "W...W", ".W.W.", "..W..", ".W.W.", "W...W" }
    stamp(im, X(-7) - 4, Y(1) - 5, eyes or { "K....", "WKK..", "WWKKK", "WWKKW", ".WKW." }, ink)
    stamp(im, X(17) - 4, Y(1) - 5, eyes or { "....K", "..KKW", "KKWWW", "WKKWW", ".KKW." }, ink)
    if o.dizzy then stamp(im, X(8) - 5, Y(13) - 1, { "KKKKK", "KWWWK", ".KKK." }, ink)
    else stamp(im, X(8) - 9, Y(12), { "K.......K", ".KKKKKKK." }, ink) end
  end)
end

-- red only has tiles to itself if it keeps inside whole 16 pixel squares: x1 to x2, y1 to y2
local function bandana(onto, x1, y1, x2, y2)
  part(onto, function(im)
    for y = y1, y2 do for x = x1, x2 do
      plot(im, x, y, shade(RED, 0.75 - (x - x1) / (x2 - x1) * 0.6 - (y - y1) * 0.03, x, y))
    end end
    for i = 0, 5 do plot2(im, x1 + 10 + 2 * i, y1 + 2 + 2 * math.floor(i / 2), RED[1]) end   -- a fold
  end)
end

local function upright(l, o)
  tail(l.tail, 34, 80, -4, 84, 12, 46)
  leg(l.body, 39, 82, 36, 91) leg(l.body, 60, 82, 62, 91)
  part(l.body, function(im)
    ball(im, 49, 68, 20, 21, FUR, { fur = true })
    ball(im, 50, 77, 13, 11, WHITE)
  end)
  bandana(l.bandana, 34, 50, 61, 61)
  for _, a in ipairs(o.arms) do arm(l.arms, a[1], a[2], a[3], a[4]) end
  if o.acorn then acorn(l.arms, o.acorn[1], o.acorn[2]) end
  head(l.head, o.x or 52, 30, o)
end

local function running(l, legs)
  tail(l.tail, 18, 62, -2, 62, 11, 22)
  for _, g in ipairs(legs) do leg(l.body, g[1], g[2], g[3], g[4], 7) end
  part(l.body, function(im)
    ball(im, 39, 65, 28, 16, FUR, { fur = true })
    ball(im, 34, 76, 13, 5, WHITE)
  end)
  bandana(l.bandana, 50, 66, 61, 77)
  head(l.head, 62, 46, {})
end

local down = { { 26, 64, 23, 78 }, { 70, 64, 75, 78 } }
local poses = {
  { "stand", 300, function(l) upright(l, { arms = down }) end },
  { "throw", 200, function(l) upright(l, { arms = { { 70, 64, 75, 78 }, { 27, 62, 10, 42 } }, acorn = { 7, 24 } }) end },
  { "throw", 200, function(l) upright(l, { arms = { { 26, 64, 23, 78 }, { 70, 60, 87, 57 } } }) end },
  { "run", 90, function(l) running(l, { { 20, 72, 9, 89 }, { 29, 74, 21, 91 }, { 52, 74, 64, 91 }, { 58, 72, 78, 88 } }) end },
  { "run", 90, function(l) running(l, { { 20, 72, 31, 90 }, { 27, 74, 41, 91 }, { 54, 74, 48, 91 }, { 58, 72, 60, 90 } }) end },
  { "dizzy", 160, function(l) upright(l, { arms = down, dizzy = true, x = 48 })
      for _, p in ipairs { { 8, 8 }, { 88, 8 } } do star(l.stars, p[1], p[2]) end end },
  { "dizzy", 160, function(l) upright(l, { arms = down, dizzy = true, x = 56 })
      for _, p in ipairs { { 8, 20 } } do star(l.stars, p[1], p[2]) end end },
  { "squashed", 300, function(l)
      part(l.body, function(im) ball(im, 47, 88, 42, 7, FUR, { fur = true }) ball(im, 9, 90, 8, 5, MASK) ball(im, 86, 90, 8, 5, MASK) end)
      head(l.head, 46, 72, { dizzy = true, sx = 1.25, sy = 0.68 }) end },
}

local s = Sprite(SIZE, SIZE, ColorMode.RGB)
local names = { "tail", "body", "bandana", "arms", "head", "stars" }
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
s:saveAs(dir .. "/raccoon.aseprite")
print("raccoon.aseprite: " .. #poses .. " poses")
