-- Paints shroomie.aseprite, a detailed Shroomie: 96x96, in full color, a layer for each part
-- of him. He's only to look at; the game's is ../mushroom.aseprite.
--
--   aseprite -b --script-param dir=resources/assets/detailed --script resources/assets/detailed/build-shroomie.lua
--
-- This overwrites shroomie.aseprite. To touch it up by hand instead, edit that, and don't run this again.

local dir = app.params.dir or "."
local SIZE, GROUND = 96, 92
local pc = app.pixelColor
local function rgb(h) return pc.rgba(tonumber(h:sub(1, 2), 16), tonumber(h:sub(3, 4), 16), tonumber(h:sub(5, 6), 16), 255) end
local function ramp(s) local r = {} for h in s:gmatch("%x+") do r[#r + 1] = rgb(h) end return r end

-- darkest first
local CAP   = ramp "6E1230 941A3A BC2847 DB3F58 EC6070 F98F92"
local SPOT  = ramp "C08A80 DDAE9C F3CFBA FDE6D4 FFF6EA"
local SKIN  = ramp "B87868 D69C84 EEBFA4 FAD8C0 FFEBDA"
local GILL  = ramp "7E4A50 A56C66 C99384"
local SHOE  = ramp "5E1030 8A1A3A B82C48 DC4A5C F07C84"
local BLUSH, MOUTH, TONGUE, EYE, EYE2, WHITE = rgb "F49A94", rgb "6A1A30", rgb "F0808A", rgb "24101E", rgb "5A3048", rgb "FFFFFF"
local INK = rgb "2C0C1E"

-- For the title he's painted plainly, like a cartoon: one shade for each part, and another
-- where the light's less than `cut`. Soft shading turns to speckles in the NES's few colors.
local plain = false
CAP.main, CAP.dark, CAP.cut = CAP[4], CAP[2], 0.30
SHOE.main = CAP[4]
SPOT.main, SKIN.main = SPOT[4], SKIN[4]

local floor, min, max, sin, cos, pi = math.floor, math.min, math.max, math.sin, math.cos, math.pi
local function inside(x, y) return x >= 0 and y >= 0 and x < SIZE and y < SIZE end
local function plot(im, x, y, c) x, y = floor(x), floor(y) if inside(x, y) then im:drawPixel(x, y, c) end end

-- a shade for the way a point faces: the light's up and to the left. Where two shades
-- meet they're dithered a little, so that round things look round.
local function shade(r, nx, ny, x, y, less)
  local nz = math.sqrt(max(0, 1 - nx * nx - ny * ny))
  local l = (-0.45 * nx - 0.6 * ny + 0.6 * nz - (less or 0) + 0.3) / 1.25
  if plain then return r.cut and l < r.cut and r.dark or r.main end
  l = l * #r
  local i = floor(l)
  if l - i > 0.72 and (x + y) % 2 == 0 then i = i + 1 end
  return r[max(1, min(#r, i + 1))]
end

local function oval(im, cx, cy, rx, ry, paint)
  for y = floor(cy - ry), floor(cy + ry) + 1 do for x = floor(cx - rx), floor(cx + rx) + 1 do
    local u, v = (x - cx) / rx, (y - cy) / ry
    if inside(x, y) and u * u + v * v <= 1 then
      local c = type(paint) == "table" and shade(paint, u, v, x, y) or paint
      plot(im, x, y, c)
    end
  end end
end

-- paint a part by itself, put a 2 pixel line around it, and lay it on `onto`
local function part(onto, paint)
  local im = Image(SIZE, SIZE, ColorMode.RGB)
  paint(im)
  local out = Image(im)
  for y = 0, SIZE - 1 do for x = 0, SIZE - 1 do
    if pc.rgbaA(im:getPixel(x, y)) > 0 then
      for dy = -2, 2 do for dx = -2, 2 do
        if dx * dx + dy * dy <= 5 and inside(x + dx, y + dy) and pc.rgbaA(im:getPixel(x + dx, y + dy)) == 0 then
          out:drawPixel(x + dx, y + dy, INK)
        end
      end end
    end
  end end
  onto:drawImage(out)
end

-- the spots, as places on a ball (left to right, up), and how big
local spots = {}
for _, s in ipairs { { -0.34, 0.50, 0.36 }, { 0.46, 0.55, 0.24 }, { 0.10, 0.10, 0.19 }, { -0.80, 0.16, 0.20 }, { 0.84, 0.14, 0.18 }, { 0.06, 0.93, 0.20 } } do   -- (and more behind, for when it spins)
  spots[#spots + 1] = { s[1], -s[2], math.sqrt(max(0, 1 - s[1] * s[1] - s[2] * s[2])), cos(s[3]) }
end
for _, s in ipairs { { 0.45, 0.45, 0.34 }, { -0.35, 0.35, 0.28 } } do
  spots[#spots + 1] = { s[1], -s[2], -math.sqrt(1 - s[1] * s[1] - s[2] * s[2]), cos(s[3]) }
end

-- his cap, its rim's middle at cx, cy. `under` is how much of its gills show, and `spin` turns it.
local function cap(onto, cx, cy, rx, ry, tilt, under, spin)
  local c, s = cos(tilt), sin(tilt)
  local function each(f) for y = 0, SIZE - 1 do for x = 0, SIZE - 1 do
    local dx, dy = x - cx, y - cy
    f(x, y, dx * c + dy * s, -dx * s + dy * c)
  end end end
  part(onto, function(im)
    each(function(x, y, u, v)
      local gx, gy = u / (rx * 0.86), (v - 3) / (4 + under)
      if v > 0 and gx * gx + gy * gy <= 1 then
        local line = floor(math.atan(u, (v + 9) * rx / 24) * 13) % 2
        if plain then plot(im, x, y, CAP.dark)
        else plot(im, x, y, GILL[line == 0 and 1 or (gy > 0.5 and 3 or 2)]) end
      end
    end)
    each(function(x, y, u, v)
      local nx, ny = u / rx, v / (v < 0 and ry or (plain and 9 or 6))
      local d = nx * nx + ny * ny
      if d < 0.999 then
        local px, py, pz = nx, v < 0 and ny or ny * 0.15, 0
        pz = math.sqrt(max(0, 1 - px * px - py * py))
        local qx, qz = px, pz
        if spin then qx, qz = px * cos(spin) - pz * sin(spin), px * sin(spin) + pz * cos(spin) end
        local r, edge = CAP, false
        for _, p in ipairs(spots) do
          local dot = qx * p[1] + py * p[2] + qz * p[3]
          if dot > p[4] then r = SPOT elseif dot > p[4] - 0.018 then edge = true end
        end
        -- the light's way, in the picture's directions and not the cap's
        local lx, ly = nx * c - ny * s, nx * s + ny * c
        plot(im, x, y, shade(r, lx, v < 0 and ly or (plain and 0 or 0.55 + 0.4 * ny), x, y, edge and r == CAP and not plain and 0.16 or 0))
      end
    end)
    -- shine
    if not spin and not plain then
      for y = 0, SIZE - 1 do for x = 0, SIZE - 1 do
        local u, v = (x - cx) * c + (y - cy) * s, -(x - cx) * s + (y - cy) * c
        local a, b = (u + rx * 0.66) / (rx * 0.10), (v + ry * 0.60) / (ry * 0.13)
        if a * a + b * b + a * b * 1.1 <= 1 then plot(im, x, y, WHITE) end
      end end
    end
  end)
end

local function arm(onto, x1, y1, x2, y2, bend)
  part(onto, function(im)
    for i = 0, 20 do
      local t = i / 20
      oval(im, x1 + (x2 - x1) * t + (bend or 0) * sin(pi * t), y1 + (y2 - y1) * t, 3.3 + 0.9 * t, 3.3 + 0.9 * t, SKIN)
    end
  end)
end

local function foot(onto, x, y)
  part(onto, function(im)
    for yy = floor(y - 8), floor(y) do for xx = floor(x - 9), floor(x + 9) do
      local u, v = (xx - x) / 8.5, (yy - y) / 7.5
      if u * u + v * v <= 1 then plot(im, xx, yy, shade(SHOE, u, v + 0.35, xx, yy)) end
    end end
  end)
end

local function face(im, x, y, o)
  local g = o.gaze or 0
  for _, side in ipairs { -1, 1 } do
    local ex = x + g + side * (11 - math.abs(g) * 0.15)
    for yy = -2, 2 do for xx = -4, 4 do       -- a blush, dotted at its edge
      local d = xx * xx / 16 + yy * yy / 4
      if d <= 0.55 or (d <= 1.1 and (xx + yy) % 2 == 0 and not plain) then plot(im, ex + side * 5 + xx, y + 8 + yy, plain and CAP.main or BLUSH) end
    end end
    if o.eyes == "shut" then
      for d = -4, 4 do for e = 0, 1 do plot(im, ex + d, y + 1 + (d * d) / 7 + e - 1, EYE) end end
    elseif o.eyes == "squeezed" then
      for d = 0, 4 do for e = 0, 1 do plot(im, ex + side * (d - 2), y - d * 0.9 + 1 + e, EYE) plot(im, ex + side * (d - 2), y + d * 0.9 + 1 + e, EYE) end end
    else
      local h = o.eyes == "wide" and 7.5 or 6.5
      oval(im, ex, y, 4.2, h, EYE)
      oval(im, ex + 0.6, y + h * 0.45, 2.6, h * 0.4, EYE2)
      oval(im, ex - 1.2, y - h * 0.42, 1.9, 2.3, WHITE)
      plot(im, ex + 2, y + h * 0.35, WHITE) plot(im, ex + 2, y + h * 0.35 + 1, WHITE)
    end
  end
  local mx, my = x + g, y + 9
  if o.mouth == "open" then
    for yy = 0, 7 do for xx = -6, 6 do if xx * xx / 36 + yy * yy / 49 <= 1 then
      plot(im, mx + xx, my + yy - 1, (yy > 3 and (xx * xx / 20 + (yy - 7) ^ 2 / 12 <= 1)) and TONGUE or MOUTH)
    end end end
  elseif o.mouth == "flat" then
    for d = -5, 5 do plot(im, mx + d, my + 1 + floor(sin(d * 1.3) + 0.5), MOUTH) plot(im, mx + d, my + 2 + floor(sin(d * 1.3) + 0.5), MOUTH) end
  else
    for d = -5, 5 do for e = 0, 1 do plot(im, mx + d, my + 3 - d * d / 8 + e, MOUTH) end end
  end
end

-- All of him. Lengths are in pixels; what's left out is as when he's standing.
local function shroomie(l, o)
  local x, y = o.x or 48, o.y or GROUND
  local w, h = o.w or 24, o.h or 38                   -- half his body's width, and its height
  local lean = o.lean or 0
  local feet = o.feet or { { -13, 0 }, { 13, 0 } }
  for _, f in ipairs(feet) do foot(l.feet, x + f[1], y + f[2]) end
  local bottom = y - 4
  local top = bottom - h
  local round = o.bare and 1 or 0
  part(l.body, function(im)
    for yy = floor(top - 2), floor(bottom) do
      local t = (yy - top) / h                        -- 0 at his top, 1 at the bottom
      local half
      if o.bare then half = w * (1 - math.abs(min(0, t - 0.5) * 2) ^ 2.6) ^ (1 / 2.2) * (t > 0.8 and 1 - (t - 0.8) ^ 2 * 2.5 or 1)
      else half = w * (0.88 + 0.16 * t) * (t > 0.75 and math.sqrt(max(0, 1 - ((t - 0.75) / 0.3) ^ 2)) ^ 0.7 or 1) end
      if half == half then
        local mid = x + lean * (1 - t)
        for xx = floor(mid - half + 0.5), floor(mid + half) do
          local nx = (xx - mid) / (half + 0.01)
          local ny = (t - 0.5) * 1.1
          local dark = (not o.bare) and max(0, 0.5 - t * 2.4) or 0    -- his cap's shadow
          plot(im, xx, yy, shade(SKIN, nx * 0.9, ny * 0.75, xx, yy, dark - 0.18))
        end
      end
    end
    face(im, x + lean * 0.5, top + h * (o.look or 0.53), o)
  end)
  for _, a in ipairs(o.arms or {}) do arm(l.arms, x + a[1], y + a[2], x + a[3], y + a[4], a[5]) end
  if not o.bare then
    local cx, cy = x + lean + (o.capx or 0), top + 2 + (o.capy or 0)
    cap(l.cap, cx, cy, o.capw or 41, o.caph or 38, o.tilt or 0, o.under or 3, nil)
  end
  for _, a in ipairs(o.hands or {}) do part(l.hands, function(im) oval(im, x + a[1], y + a[2], 4.2, 4.2, SKIN) end) end
  if o.flying then cap(l.cap, o.flying[1], o.flying[2], 27, 20, o.flying[3], 3, o.flying[4]) end
end

local low = { { -22, -17, -30, -12, -2 }, { 22, -17, 30, -12, 2 } }
local poses = {}
local function pose(tag, ms, o) poses[#poses + 1] = { tag, ms, o } end

for i = 0, 7 do                                       -- breathing, and a blink
  local b = sin(i / 8 * 2 * pi)
  pose("idle", i == 6 and 110 or 140, { h = 38 + b * 1.2, w = 24 - b * 0.5, caph = 38 - b * 0.8, capw = 41 + b * 0.6,
    eyes = i == 6 and "shut" or nil, arms = { { -22, -17, -30, -12 + b, -2 }, { 22, -17, 30, -12 + b, 2 } } })
end
for i = 0, 7 do                                       -- walking to the right
  local a = i / 8 * 2 * pi
  local up = math.abs(sin(a)) * 3
  local function step(p) return { 2 + 13 * cos(p), -max(0, sin(p)) * 7 + up } end
  pose("walk", 80, { y = GROUND - up, lean = 2, tilt = 0.05 + 0.04 * sin(2 * a), gaze = 6, h = 37 + up * 0.5, mouth = "smile",
    feet = { step(a + pi), step(a) }, arms = { { -21, -17, -27 - 4 * cos(a), -11, -2 }, { 22, -17, 29 - 4 * cos(a), -13, 2 } } })
end
pose("jump", 90, { h = 26, w = 29, capw = 45, caph = 27, eyes = "squeezed", feet = { { -19, 0 }, { 19, 0 } }, look = 0.5,
  arms = { { -28, -11, -37, -6 }, { 28, -11, 37, -6 } } })
pose("jump", 80, { y = 86, h = 42, w = 20, capw = 32, caph = 41, eyes = "wide", mouth = "open", feet = { { -8, 4 }, { 8, 4 } }, look = 0.52,
  arms = { { -16, -18, -22, -8 }, { 16, -18, 22, -8 } } })
pose("jump", 110, { y = 80, h = 36, caph = 36, mouth = "open", feet = { { -14, 1 }, { 13, -2 } },
  arms = { { -22, -18, -34, -25, 0 }, { 22, -18, 34, -25, 0 } } })
pose("jump", 110, { y = 84, h = 38, w = 21, capw = 44, caph = 34, capy = -4, under = 8, eyes = "wide", mouth = "open", feet = { { -15, 2 }, { 15, 2 } },
  arms = { { -19, -20, -32, -28, 0 }, { 19, -20, 32, -28, 0 } } })
pose("jump", 130, { h = 21, w = 34, capw = 46, caph = 19, eyes = "squeezed", feet = { { -24, 0 }, { 24, 0 } }, look = 0.46, mouth = "flat",
  arms = { { -32, -8, -40, -4 }, { 32, -8, 40, -4 } } })
for i = 0, 7 do                                       -- floating, with his cap for a parachute
  local a = sin(i / 8 * 2 * pi)
  pose("glide", 110, { x = 48 - a * 2, y = 90, h = 30, w = 21, capy = -17, capx = a * 3, capw = 43, caph = 32, tilt = a * 0.10, under = 11, bare = false,
    mouth = "open", look = 0.5, gaze = a * 2, feet = { { -11 - a * 3, 0 }, { 11 - a * 3, -1 } },
    arms = { { -19, -19, -33 + a * 2, -42 - a * 3, -3 }, { 19, -19, 33 + a * 2, -42 + a * 3, 3 } },
    hands = { { -34 + a * 2, -45 - a * 3 }, { 34 + a * 2, -45 + a * 3 } } })
end
pose("throw", 160, { x = 49, lean = -5, tilt = -0.2, capw = 39, caph = 35, gaze = 6, mouth = "flat", arms = { { -20, -17, -27, -10 } }, hands = { { 30, -46 } } })
for i = 0, 5 do                                       -- off it goes
  pose("throw", 70, { x = 26, h = 35, w = 22, bare = true, lean = i < 2 and 4 or 1, gaze = 3, mouth = "open", look = 0.45, arms = { { 20, -12, 34 - i, -16 + i } },
    feet = { { -11, 0 }, { 13, 0 } }, flying = { 66 + min(i, 2) * 1, 42 - i * 3, -0.12, i / 6 * 2 * pi } })
end

-- as he is on the title (build-title.lua)
pose("title", 100, { plain = true, h = 30, w = 21, capy = -17, capw = 43, caph = 32, under = 14, mouth = "open", look = 0.53,
  feet = { { -13, 0 }, { 13, 0 } }, arms = { { -23, -18, -33, -42, -4 }, { 23, -18, 33, -42, 4 } }, hands = { { -34, -45 }, { 34, -45 } } })

local s = Sprite(SIZE, SIZE, ColorMode.RGB)
local names = { "feet", "body", "arms", "cap", "hands" }
local layers = {}
for i, n in ipairs(names) do layers[i] = i == 1 and s.layers[1] or s:newLayer() layers[i].name = n end
for f, p in ipairs(poses) do
  if f > 1 then s:newEmptyFrame(f) end
  s.frames[f].duration = p[2] / 1000
  local l = {}
  for _, n in ipairs(names) do l[n] = Image(SIZE, SIZE, ColorMode.RGB) end
  plain = p[3].plain or false
  shroomie(l, p[3])
  for i, n in ipairs(names) do if not l[n]:isEmpty() then s:newCel(layers[i], f, l[n], Point(0, 0)) end end
end
local i = 1
while i <= #poses do
  local j = i
  while poses[j + 1] and poses[j + 1][1] == poses[i][1] do j = j + 1 end
  s:newTag(i, j).name = poses[i][1]
  i = j + 1
end
s:saveAs(dir .. "/shroomie.aseprite")
print("shroomie.aseprite: " .. #poses .. " frames")
