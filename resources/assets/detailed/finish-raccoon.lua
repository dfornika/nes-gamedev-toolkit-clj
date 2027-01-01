-- From the detailed raccoon to the one in the game. First, in libs/asset-tools:
--
--   clojure -X:convert-sprites :in '"../../resources/assets/detailed/raccoon.aseprite"' :out '"target/raccoon"' \
--     :scale 1/2 :scale-by :common :backdrop 0x0B \
--     :palettes '[[0x0F 0x00 0x30] [0x0F 0x15 0x36] [0x07 0x17 0x37]]'
--
-- and then this, at the top of the repository, which cleans up what that left and
-- makes resources/assets/raccoon.aseprite, with the detailed one's poses and times:
--
--   aseprite -b --script-param dir=resources/assets --script-param converted=libs/asset-tools/target/raccoon.png \
--     --script resources/assets/detailed/finish-raccoon.lua

local dir, pc = app.params.dir, app.pixelColor
local detailed = app.open(dir .. "/detailed/raccoon.aseprite")
local sheet = Image { fromFile = app.params.converted }
local W = detailed.width // 2

local function rgb(r, g, b) return pc.rgba(r, g, b, 255) end
-- as NES.cljs and Aseprite's palette show them
local black, gray, white = rgb(0, 0, 0), rgb(0x79, 0x79, 0x79), rgb(255, 255, 255)
local red, cream
local seen = {}
for p in sheet:pixels() do if pc.rgbaA(p()) > 0 then seen[p()] = (seen[p()] or 0) + 1 end end
for c in pairs(seen) do
  local r, g, b = pc.rgbaR(c), pc.rgbaG(c), pc.rgbaB(c)
  if r > 200 and g < 100 then red = c elseif r > 240 and g > 180 and g < 210 and b > 170 then cream = c end
end

local s = Sprite(W, W, ColorMode.RGB)
s.layers[1].name = "raccoon"
for f = 1, #detailed.frames do
  if f > 1 then s:newEmptyFrame(f) end
  s.frames[f].duration = detailed.frames[f].duration
  local im = Image(sheet, Rectangle((f - 1) * W, 0, W, W))
  for ty = 0, W - 1, 8 do for tx = 0, W - 1, 8 do
    local reds = 0
    for y = ty, ty + 7 do for x = tx, tx + 7 do if im:getPixel(x, y) == red then reds = reds + 1 end end end
    for y = ty, ty + 7 do for x = tx, tx + 7 do
      local c = im:getPixel(x, y)
      if reds < 16 then                  -- no bandana here: it's fur
        if c == red then im:drawPixel(x, y, gray) elseif c == cream then im:drawPixel(x, y, white) end
      elseif c == red and y > 0 and y % 8 == 0 and ty == 24 then im:drawPixel(x, y, black)   -- under his chin
      end
    end end
  end end
  s:newCel(s.layers[1], f, im, Point(0, 0))
end
for _, t in ipairs(detailed.tags) do s:newTag(t.fromFrame.frameNumber, t.toFrame.frameNumber).name = t.name end
s:saveAs(dir .. "/raccoon.aseprite")
