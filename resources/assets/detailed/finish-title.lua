-- Cleans up the title picture, after both conversions that build-title.lua describes: where
-- making tiles alike left flecks, the exact tile goes back. Each of these can cost a tile.
--
--   aseprite -b --script-param exact=libs/asset-tools/target/title.png --script-param title=resources/assets/title.png \
--     --script resources/assets/detailed/finish-title.lua

-- column and row, in 8x8 tiles
local flecked = { { 5, 1 }, { 6, 1 }, { 2, 4 }, { 1, 7 }, { 23, 7 }, { 12, 7 }, { 30, 7 }, { 7, 17 }, { 30, 3 }, { 4, 20 }, { 14, 19 }, { 12, 21 } }
local exact, title = Image { fromFile = app.params.exact }, Image { fromFile = app.params.title }
for _, t in ipairs(flecked) do for y = t[2] * 8, t[2] * 8 + 7 do for x = t[1] * 8, t[1] * 8 + 7 do
  title:drawPixel(x, y, exact:getPixel(x, y))
end end end
title:saveAs(app.params.title)
