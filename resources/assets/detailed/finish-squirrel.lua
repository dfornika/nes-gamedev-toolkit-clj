-- From the detailed squirrel to the one in the game. First, in libs/asset-tools:
--
--   clojure -X:convert-sprites :in '"../../resources/assets/detailed/squirrel.aseprite"' :out '"target/squirrel"' \
--     :scale 1/2 :scale-by :common :backdrop 0x01 :palettes '[[0x0F 0x27 0x37]]'
--
-- (the backdrop's only for its comparison picture) and then this, at the top of the repository, which
-- makes resources/assets/squirrel.aseprite, with the detailed one's poses and times:
--
--   aseprite -b --script-param dir=resources/assets --script-param converted=libs/asset-tools/target/squirrel.png \
--     --script resources/assets/detailed/finish-squirrel.lua

local dir, pc = app.params.dir, app.pixelColor
local detailed = app.open(dir .. "/detailed/squirrel.aseprite")
local sheet = Image { fromFile = app.params.converted }
local W = detailed.width // 2

local s = Sprite(W, W, ColorMode.RGB)
s.layers[1].name = "squirrel"
for f = 1, #detailed.frames do
  if f > 1 then s:newEmptyFrame(f) end
  s.frames[f].duration = detailed.frames[f].duration
  s:newCel(s.layers[1], f, Image(sheet, Rectangle((f - 1) * W, 0, W, W)), Point(0, 0))
end
for _, t in ipairs(detailed.tags) do s:newTag(t.fromFrame.frameNumber, t.toFrame.frameNumber).name = t.name end
s:saveAs(dir .. "/squirrel.aseprite")
