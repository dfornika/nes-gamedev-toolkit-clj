# The Legend of PoCo

A little top-down adventure, made by changing text and pictures and seeing
what happens.

## The loop

Start the live environment (once), and open the page it serves:

```bash
cd games && npm run dev      # then http://localhost:9500
```

In the REPL, in `cartridj.repl`:

```clojure
(play! (poco.core/build))    ; build the game and run it in the emulator
```

Change something, save, run that line again: a new game, in under a second.

## What to change

| File | What's in it |
|------|--------------|
| `src/cljc/poco/world.cljc` | **The screens**, drawn with letters (`T` tree, `A` over `I` a tall fir, `^` over `|` a dark one, `:` the dark forest's trail, `~` water, `=` path, `#` brick, `d` door, `c` a shop's counter, `P` and `M` pizza and milk for sale, `w` and `W` a shop's awning and window, `_` wooden floor, `s` a stick to pick up, `S` a sign, `F` and `C` a burning cauldron, `R` a gray road, `s` the sword, `B` the black bar at the top: the first row, always). Add a screen, add a door to it. |
| `resources/assets/tiles.edn` | **The background's tiles**: each a cell of a tilesheet (`tiles/outdoors.png`) or a drawing in text (`. 1 2 3`), its palette by name, and what it's like to walk into (`:kind`). `:over` draws one on another (the stick on the floor). The colors are in `palettes.edn`. See "Drawing the background". |
| `src/cljc/poco/art.cljc` | **How things look**: reads those files, and puts the pictures and colors together; which picture is which step of the walk (`poses`, from `poses.edn`). |
| `resources/assets/items.edn`, `palettes.edn` | **The items**, as data: each one's drawing (text, a letter a pixel), palette (by name), words, and whether you start with it. `src/cljc/poco/items.cljc` reads and checks them (`cartridj.assets`). |
| `resources/assets/players.edn` | **Who you can play as**: four names, and three colors each. See "Choosing a player". |
| `src/cljc/poco/choose.cljc` | **The screen where you choose**: the curtain, the stage, the words, and who stands where. |
| `src/cljc/poco/menu.cljc` | **The items screen's layout** (slots, where the words go). |
| `src/cljc/poco/talk.cljc` | **What the game says** in its window: finding an item, signs (a screen's `:sign` in `world.cljc`), and people (`:says`). See "Talking". |
| `src/cljc/poco/story.cljc` | **What the game remembers**, and what people say because of it (their `:talks` in `world.cljc`). See "The story". |
| `src/cljc/poco/sounds.cljc` | **The sound effects**, as data: each one's channel, pitch, how fast it fades and how it slides. See "Sounds". |
| `src/cljc/poco/title.cljc` | **The title**: what's on top of the picture. See "The title". |
| `src/cljc/poco/core.cljc` | **The rules**: walking speed (`pace-speeds`), how fast the legs move (`stride`), the player's feet. |
| `resources/assets/sprites/{player,enemies}/*.png` | **The player and the enemies**, drawn in Aseprite (16x32, one file per picture; `player.ase`, `teenager-01.ase`... are the Aseprite files they come from). They share the four sprite palettes, so they're imported together. The NPCs and the items are drawn in `sprites/npcs` and `sprites/items`, and aren't in the game yet. | |

After changing the PNGs, turn them into data again:

```bash
cd games/poco && clojure -T:build import
```

(It says exactly which 8x8 tile uses too many colors, if one does: a sprite
tile can have three colors plus see-through.)

## Drawing the background

The background's tiles are cells of tilesheets, `outdoors.png` and `scenery.png` (the grass, flowers, trees,
path, road and water) in `resources/assets/tiles`: 16x16 pixels each, eight to a row (each tile's
`:source` in `tiles.edn` says which cell). Draw them in a pixel editor, then:

```bash
clojure -T:build tiles
```

which reads the cells into `sheets.edn` (that's what the game builds from). Rules:

- transparent pixels show the backdrop color (the grass's green), and so do
  pixels painted exactly that green (`$1A`: Aseprite has a near-identical
  chartreuse, `$19`, which is not it);
- every other pixel has to be exactly one of the tile's palette's three colors
  (in `palettes.edn`; the NES palette of Aseprite and LibreSprite has them),
  or `clojure -T:build tiles :nearest? true` takes the closest of the three;
- a new tile is a new entry in `tiles.edn` with a `:source` cell (add the
  cell to the sheet, and its colors to a palette if need be).

Mistakes are listed with the tile, the cell and the pixel.

**The path and the water have edges.** In a map the path is just `=`: the build looks at what's next to each block of path, and gives it
a ragged edge towards the grass, a round corner, or none where it goes on (or meets one of its `:joins`, like
a road). It's drawn in `scenery.png` as one round patch, two blocks by two (rows 2 and 3, on the left), and a block with the
four corners on the inside of a bend (next to it). Change those five and every path changes. The edge has to be about 3
pixels deep where two blocks meet, or it won't line up. The water works the same way (its five
blocks are to the right of the path's). For something else with edges, draw its five blocks, and list it in `:edged` in `tiles.edn`.

To draw with only the game's colors, `clojure -T:build palettes` writes
`resources/assets/palettes/*.gpl`: one file per palette in `palettes.edn` (its
backdrop and three colors, four swatches) and `poco-all.gpl`. In Aseprite:
Palette Options > Preset > Open Palette.

## Drawing a whole house

Big things don't have to be drawn a cell at a time. Draw the whole house in Aseprite, anywhere on a canvas
(with the player next to it, for scale, if you like), and save the `.ase` in `resources/assets/sprites/free-form`:
no exporting. Then:

1. List it in `:pictures` in `tiles.edn`: its file, the palettes it may use, and which of its blocks are `:doors`.
2. `clojure -T:build pictures` cuts it into blocks (`pictures.edn`), and draws `target/pictures/<id>.png`: the house
   with its blocks numbered, and a red box round any block it can't use.
3. Say where it stands in a screen in `world.cljc`: `:pictures [{:picture :brents-house :at [7 2]}]`. It covers
   whatever the rows say there.

After changing the drawing, it's just step 2 again.

**A template and a checker, for LibreSprite.** `sprites/free-form/template.ase` is one screen of grass, with PoCo for
scale and the palettes a house can use along the bottom, to pick colors from. Open it, *save it under another name*,
and draw on the layer called `house`, not touching PoCo or the swatches (they're left out when the house is cut up,
as long as they stand apart from it). Its color 0, the pink one, is see-through; black is the next one.

`libresprite/nes-check.js` tells you, without leaving the editor, what step 2 would say. To install it, copy it into the
folder that Scripts > Open Folder opens, then Scripts > Rescan scripts. Run it from that menu with a drawing open:
it shows the house cut into blocks, with a red box round any that can't work and a yellow one round any that need a second
palette of the house's own, and says what to put in `tiles.edn` and `palettes.edn`. "Next problem" selects each
in the drawing, and the grid moves to where the blocks are cut. It never changes a pixel, but it does change the selection. After
changing a palette, `clojure -T:build palettes` puts the new colors in the script: copy it over again. (It's
JavaScript, for LibreSprite 1.3. Aseprite's scripts are Lua, so it won't run there, but the template will open.)

What to know while drawing:

- Give it an outline with no gaps: the canvas is taken away up to the outline, so white walls on a white canvas are fine.
- Only the biggest thing on the canvas is taken. Anything standing apart from it is left out. With two houses on
  one canvas, say which with `:at [x y]`, a pixel that's in it.
- Each 16x16 block can have three colors and the grass's green. The drawing is never repainted.
- Big plain areas and straight lines are cheap; slopes and details cost tiles. A house can have
  about 180 different 8x8 tiles if it has its area to itself (Brent's takes 81, Jeff's 66, Tyler's 65); the import says how many yours has.
- Leave a see-through or plain margin round it on the canvas: what's in the top left corner is taken for the canvas.
- Prairie Avenue has a palette of its own, `:prairie` (gray, cream and dark brown), for its houses, road and sidewalks.
  Dan's house and the trees beside it fill an area to themselves (`:dans-street`, 231 of 256 tiles).
- A screen has four palettes. Three are the same on every street (grass, trees, wood), so a house has the fourth, which it
  shares with the road: `:asphalt` (gray, white and black) at Brent's, `:cedar` (gray and two browns) at Jeff's and Tyler's.
  But a house can use the other three as well, a block at a time: `:palettes [:asphalt :wood]` is
  a gray house that can have a wooden door, if the door fills whole blocks.
- A house's tiles go with those of the area its screen is in, which has room for 256 (see "Areas"). A screen with a house gets
  an area of its own unless it says otherwise, and two houses can share a screen or an area if they fit.

**Where the art lives** (the Windows folder has the same layout, so copying
is one-to-one):

```
resources/assets/
  tiles/outdoors.png            the background's tilesheets (tiles.edn says which cell is which)
  tiles/scenery.png
  sprites/player/player-NN.png  the player's pictures, and player.ase they come from
  sprites/enemies/teenager-NN.png  the enemies' (poses.edn: how each is drawn)
  sprites/npcs/*.ase            the other characters (not in the game yet)
  sprites/items/items-01.ase    the items' art (not in the game yet)
  sprites/free-form/*.ase       houses, drawn whole (see "Drawing a whole house")
  *.edn                         data: items, palettes, tiles; generated: sheets.edn, pictures.edn, sprites/sprites.edn
```

**Windows to WSL:** if the editor is on Windows, `bin/fetch-art` copies the
pictures between the Windows copy of the game's art and `resources/assets` here
(only newer files, only `.png`, `.ase` and `.aseprite`). Give it the Windows
copy of the game's folder: the one that has a `resources` folder in it (or that
folder, or the `resources/assets` inside it: it finds the right one, and says
which, and where the files are going). A WSL path or a Windows one will do:

```bash
bin/fetch-art --dry-run /mnt/c/Users/you/Code/game-dev/poco   # what would be copied, without copying
bin/fetch-art --push /mnt/c/Users/you/Code/game-dev/poco      # once: the repo's pictures -> Windows, to edit
```

and after drawing (`--watch` keeps copying while you work):

```bash
bin/fetch-art && clojure -T:build tiles
```

The folder is remembered (in `.art-dir`, which git ignores) after the first time,
so it can be left out; or set `POCO_ART_DIR`. A folder that isn't a copy of the
game's art (nothing in it called `tiles` or `sprites`, or folders here that the game
doesn't have) is refused, and nothing is copied.

## Drawing the player

Name each picture `player-NN.png`. `sprites/player/poses.edn` says which is
which: for each direction (`:down :up :left :right`) a `:stand` picture and a
`:walk` cycle of four and a `:swing` of two (08 and 09 facing us, 10 and 11
facing away, 12 and 13 facing right: the first is the weapon going up, or held up while B is held, and the second as it comes down). Walking with it held up isn't drawn separately: it's the first swing picture down to the knees over the bottom row of the walk's tiles, the feet (poses 7 to 10, `raised-cut` in `art.cljc`), until there are pictures for it. `(poco.art/missing)` lists the ones named but not
imported yet; they're drawn as that direction's standing picture, so the
game always works. Left is drawn as right, mirrored (`:left {:mirror :right}`), so
side-on art only needs to be made facing right. Walking diagonally has pictures of its own, half turned
(`:down-right` and `:up-right`, 14 to 19, in `player-diagonal.ase`); the left ones are mirrored.

**Colors of the sprites:** the NES has four sprite palettes of three colors,
and every 8x8 tile of a picture has to fit in one of them (the importer says
which tile doesn't). Two are always loaded (`shared-palettes` in `import.clj`):

- **The player's** (slot 0): dark (hair, trousers and shoes), shirt, and skin. Nothing else is
  drawn in it, so changing its three colors makes a different player and changes nothing else.
  The stick and the sword in the player's hand are in the player's picture, so they change too. Keep the dark
  one lighter than black: the floors indoors are black, and hair and legs wouldn't show.
- **Everything that stays the same** (slot 1): crimson, brown and skin, for the hearts, the coins, the
  explosion, the slash, and the people who suit it.

The other two are for *guests*: the other characters (the teenager, the NPCs) bring
palettes for the tiles that don't fit slot 1, one or two each, and a
screen that has that character in it loads them (`:npcs` and `:enemies` in
`world.cljc`). A character that only uses slot 1's colors costs nothing (Bruno). The teenager
brings one (black, steel blue, skin); Ron, Denise and the shopkeeper bring two. So far a screen can only have
one guest, even if they bring one palette: the game won't build with two. The importer says so if a
character needs more than there's room for.

**The teenager** (`enemies/poses.edn`): a standing picture and two steps for
each way he faces (right, down, up; left is right mirrored). Three modes: he
wanders (walks one way for a while, or stands, then thinks again), and when
the player is within `enemy-notice-range`, he chases or flees, as his
`:when-close` in `world.cljc` says (`:chase`, `:flee` or `:either`: picks each
time). The numbers (`enemy-walk-frames`, `enemy-pause-odds`,
`enemy-alert-frames`...) are at the top of `core.cljc`. He's stunned while he
flickers after a hit, can't walk through walls or the player, and only moves
in the screen you're in.

A beaten teenager leaves a coin, and is back where he started after about 45 seconds (`away-seconds` in
`core.cljc`), but only once the player's in another screen. If his coin's still there, he takes it back.
The coin counter stops at 99.

**More enemies** are more entries in a screen's `:enemies`: up to five characters a screen,
people included (the NES draws 64 sprites, and each takes 8). The code for them is there once and
runs for each in turn (`each-enemy` in `core.cljc`), with an enemy's number in X; what's
different about each is in tables (`enemy-tables`), 5 bytes an enemy, and what changes is in
variables, 8 bytes an enemy. They remember where they were and how hurt they are when you leave
the screen. They walk through each other. With more than 8 sprites side by side (four characters in a row) the
NES leaves some out.

The importer reuses a tile that's another one flipped (the sprite attributes
flip it back), to save tiles. Sprites and the background have a pattern table
each (256 tiles each: `poco.art/sprite-tiles` and `poco.art/tiles`; see
`:sprite-tiles` in `cartridj.runtime/program`), so the sprites' tiles number
from their own 0, and the explosion's, the teenager's and the player's
pictures all fit.

**How pictures are drawn:** every picture the game can show (each step of
each direction of the player and the characters, the explosion) is listed
once in `poco.art/all-pictures`, and the ROM keeps its pieces as data
(`picture-tables`). `draw-picture` in `core.cljc` draws any of them from its
number, so a new picture costs a few bytes of data, not code.

**Palette sets:** the background has four palettes at a time, and which four can depend on the screen. `:palette-sets` in `tiles.edn` lists the sets (the world's four are the top-level `:palettes`): `:indoors` (black backdrop, flame, iron and screen palettes, for the house) and `:streets` (grass, trees and a gray palette instead of water, for roads). A screen asks for one with `:palettes :streets` in `world.cljc`, and the set is loaded when you walk in. A tile's `:palette` is a name; it's colored by the screen's set, and the game won't build with a screen that uses a tile whose palette the set doesn't have (a `R` road, the gray path, needs `:streets`; water needs the world's). `:wood` is always the fourth, so the brick, the doors and the text box look the same everywhere. A screen with gray roads can't have water in it. A set can color the same drawings differently, with `:recolor {:home :blue-paper}`: whatever's drawn in `:home` is in `:blue-paper` there, which is how the four friends' houses share their furniture.

**Furnished rooms:** Dan's house uses the `:home` set: wallpaper and floorboards, white kitchen things, green ones, and wooden ones (`:wood`). The furniture is all in `sprites/free-form/furniture.ase`, a piece at a time with gaps between, and each piece is one of the `:pictures` in `tiles.edn`, so a room is a floor of `b`s in `world.cljc` and a list of what stands where. Every palette in the set has the floor's brown, so that a block with a chair leg in it can have floor round the leg. A picture with `:kind :empty` is walked on (the rug), and one for a black screen says `:backdrop :black`. What's under something to pick up is `:on` in its `:pickup`.

**Areas:** each part of the world has its own set of 256 tiles and its own list of 256 kinds of block, so new art for one doesn't use up room in another. Say which a screen is in with `:area` in `world.cljc`, with any name you like (not `:cave`: that's the cave's):

    [:dark-forest
     {:exits {:left :field-right}
      :area :forest
      ...

That's all there is to it: the build looks at the maps of an area's screens and gives it the tiles and blocks they use, with the 52 tiles that every set starts with (the floor, and the text box's letters and frame). Something used in two areas is in both, so screens that look alike should share one. Without an `:area`, a screen with a picture is in an area named for the picture, and any other is in `:world`. If an area needs too much, the build says so, and which screens it has. `(map (fn [[area {:keys [tiles blocks]}]] [area (count tiles) (count blocks)]) poco.world/areas)` in the REPL says how full each is. There's room for 29 areas besides the cave, which has a set of its own too, as the title and the items screen do.

**Screens in the ROM:** a screen is stored as one byte a block (`poco.blocks`: 240 bytes, which kind of block, as its area numbers them), its 64 attribute bytes, and what's solid; four tables for each area say which tiles make up each kind of block, and `draw-blocks` writes them out when you walk in. (The plain way, cartridj's `pack`, is about 2,000 bytes a screen, because every block is four different tiles, which don't pack: about 530 bytes now.) The tests read video memory back (the test harness keeps what's written through `$2006`/`$2007`) to check every screen is drawn as its map says.

**Checking the map:** `clojure -T:build check` (also run first by `clojure -T:build rom`), or `(poco.check/report)` in the REPL, says in words what's wrong with the map: exits with no way back, gaps that don't line up with the gap on the other side (named by rows or columns of blocks), doors that go nowhere or arrive in a wall, and pickups that aren't where the map draws them. The tests fail on the same problems.

## In the game

D-pad: walk. A: read a sign or talk to someone (face them, close up; A or B closes the text). People and the teenager can't be walked through. Going diagonally, you go on facing the way you were. B: swing the stick (once you've picked it up) or the wooden sword. Keep holding it and the weapon stays up, and you can walk about without turning; let go to swing it again. The stick hits what's just in front of you. The wooden sword, which lies on the floor in front of Ron in Jeff's house, goes all the way round from one side of you to the other, hitting as it goes, reaches further, and takes two hits off instead of one (`sword-reach`, `sword-sweep`, `sword-damage`). The teenager wanders about, and explodes after three hits. Start: the items screen (D-pad moves the cursor; A eats the pizza, if you've lost a heart: `:hearts` and `:use` in `items.edn`; Start or B goes back). There's always another slice in the house on Prairie Avenue, unless you're carrying one.

**Shops.** Honey and Milk, in the strip mall at the west end of Prairie Avenue, sells pizza and milk for coins, from the cave or left behind by a beaten teenager: face one and press A. A screen's `:wares` in `world.cljc` say what's for sale, where, and for how much (1 to 9 coins). You can carry one of each thing. The coin counter shows on every screen.
 Select: back to the title.
Walk through a gap in the trees into the next screen, or into the brick house's door to go inside (and out again through the door at the bottom). There's a stick lying on the floor inside: walk over it to pick it up (then look in the items screen). You start without it; `starting` in `poco.items` says what you begin with. Walking diagonally is no faster than straight: both directions are slowed to 0.7071 (1 / the square root of 2) of the speed. The player takes six frames to get up to speed and coasts for about as long when the D-pad is let go (`pace-speeds`); a door stops them.

**The title** is a picture, `title.png` in `resources/assets/title`, with its four palettes in `title.edn`. Its blue sky is the backdrop, and
each 16x16 block has to keep to one palette besides; a dark blue that's in all four is what lets things in different ones meet. `build-title.lua`
there paints it, and says how to run it; `title.aseprite` has it in layers, to change by hand (export it over `title.png`, and don't
run the script again, as it paints over both). Then `clojure -T:build title` makes it into tiles. It has a set of 256 to itself, and there are
more in the picture than that, so the ones that look most alike are made the same (it says how far off the worst is). The words PRESS START, the flash
on the letters, and where the players walk in to are in `title.cljc`, and the code is `title` in `core.cljc`.

**Choosing a player:** Start on the title goes to a stage with a red curtain, where Dan, Brent, Jeff and Tyler stand under an
arrow. Left and right move it, Start or A begins, and B goes back. They're one drawing in four sets of colors (`players.edn`), and
play the same. On that screen each has a sprite palette, all four there are. After that the one who was chosen (`:who`) has the
player's, which every screen loads as it's drawn (`player-palette` in `core.cljc`). The arrow starts on whoever was played last.

**Hearts and damage:** the player starts with `start-hearts` (3, in `core.cljc`; someone can give them room for more, up to `most-hearts`, 5), drawn as sprites in the top left (a full heart for each left, an outline for each lost: `art/hearts`, in the red of the sprite palette that isn't the player's). An enemy that touches the player (and isn't stunned) takes a heart off them, and then they flicker for `invincible-frames` (60), when nothing can hurt them. With no hearts left it's game over: back to the title, and Start gives a new game with all of them.

**Talking:** words come up in a window with a frame, typed out a letter at a time, with the name of whoever's talking in the top of it. A or B finishes the page, then goes on to the next one or closes the window. Everyone stays where they are meanwhile. Write what someone says as sentences, and the game wraps them (24 letters a line, three lines a page):

    :npcs [{:kind :ron, :x 112, :y 72
            :says ["IT IS DANGEROUS TO GO ALONE!" "TAKE THE SWORD."]}]

Each string starts a new line, and `:page` between two of them waits for A and starts a clear window. The name is the `:kind`, unless you give a `:name`. A message can be about 200 letters. The letters are capitals, digits and `! . , ' : - ?`.

**The story:** what someone says can depend on what's happened and what the player's carrying. In place of `:says`, give them `:talks`: they say the first that fits, and the last has to be one that always does.

    :talks [{:has :milk, :not-done :brought-milk
             :says ["OH, YOU GOT THE MILK! THANK YOU!"]
             :takes :milk, :does :brought-milk, :heart true}
            {:says ["HELLO."]}]

`:has` is an item, and `:done` and `:not-done` are things that have happened: `facts`, in `poco/story.cljc` (room for 8). Then `:takes` takes an item, `:does` remembers a fact, and `:heart true` gives one more heart. The first errand is Mom's, in the house on Prairie Avenue: she's out of milk.

**The bar:** the first row of every screen's map (`BBBBBBBBBBBBBBBB`, 16 pixels) is a black bar across the top of the screen, where the hearts are. It's the last color of `:wood` (the dark brown it was is black now; the bricks' outlines and the text box are black too), so it's the same in every screen. A screen's top, and its gap for an exit up, is the second row; leaving by the top is walking up into the bar. The map check says if a first row isn't the bar.

**The sword's slash** is the sword at five angles for each way the player faces, from one side of them, round
the front, to the other, in `sprites/effects`: `slash-right-01.png` to `-05` (32x48; the left's are these,
mirrored), and `slash-down-` and `slash-up-` (48x32). The ups are the downs turned right round, which saves
tiles, but they don't have to be. (`slash-right.ase` and `slash-down.ase` have them as frames.) Each is 8 tiles at
most: more, and there'd be fewer sprites left for a screen's enemies. `art/slash-places` says where they go, and
`sword-sweep` where each hits. They have to use the colors of the sprite palette that stays the same (crimson, brown, skin). While it's going round, the player's picture has nothing in their hand
(`player-sword-14.png` and `-15`); `player-sword-08.png` and so on are the sword held up (`:sword` in
`sprites/player/poses.edn`).

**Sounds:** the stick and the sword swish, a hit thumps, a teenager explodes, coins ring, and words tick as they're typed. Each is a line in `poco/sounds.cljc`: one burst of four numbers to the sound chip, which fades it and slides its pitch by itself. To add one, give it a line there and put `(play-sound :its-name)` in `core.cljc` where it happens (it changes only A). A sound cuts off the one before it on its channel. The triangle channel is kept free for music. The Sound tab in NES.cljs, on its own console, shows each channel as it plays.

**Music:** a tune for the title, the streets and the cave, from MIDI files: put `town.mid` in `resources/assets/music` and run `clojure -T:build music`. See the README there for what the NES can and can't do with one.

## Looking inside

The emulator's tabs show the game's variables (`screen`, `facing`, `pose`,
`player`), and the **Feet** overlay draws the box that bumps into things.
Try changing `player/x` in the Lens while it runs.

To look inside a ROM you've built (`clojure -T:build rom`, from `games/poco`) in
[nes-cljs](https://dfornika.github.io/nes-cljs/), open the two files it writes to `target/roms`
together: `legend-of-poco-alpha.nes`, and `legend-of-poco-alpha.debug.edn`, its names
file. Every build moves the variables about, so the two have to be from the same one:
the names file says which, and nes-cljs doesn't use it with any other. (The overlays are code,
so they're only in the live environment.)

## Tests

`npm run test:node` (from `games/`) plays the game on a simulated CPU: it
walks the player round and checks the walls, the walk and the doors.

## The cartridge

PoCo is an MMC1 cartridge (mapper 1): `:mapper :mmc1` in `core.cljc`. Its program
is in the first bank (showing from reset) and runs on into the last, as on a
plain NROM cartridge. That's 32 KB for everything that always has to be there: the rules, the
cave, the letters. What the game only needs a piece of at a time is in banks of its own (`:bank-tables`):

- **The screens** (`poco/room.cljc`): for each, a 64-byte record of its exits, doors, sign, item,
  people and colors (`room/layout` says what's where), then its blocks, attributes and what's solid.
  26 screens fit in a bank, and more go in the next one on their own.
- **The areas' blocks** (`poco/blocks.cljc`): for each area, which four tiles each kind of block is made of, 1 KB. They're read
  where they are, by a routine in the last bank (`:draw-blocks`), and 16 areas fit in a bank.
- **The words** (`poco/talk.cljc`): a byte a letter and 28 for the top of the window, at most 240 for a message and 255 messages.

Arriving in a screen copies all of it to RAM (`load-screen` in `core.cljc`: `:room`, `:screen-blocks`,
`:screen-attrs`, `:screen-solid`), and the rules read it there: `(room/at :sign)` is the sign of the
screen the player's in, whichever that is. So the rules are written once, not once a screen, and a
new screen takes 3 bytes of the 32 KB (where to find it). There's room for 254 screens. A screen can
have 4 doors and 6 characters (but there are only sprites for five of them: see "More enemies").

The routines that switch banks (`:copy-from-bank` and `:draw-blocks`) are in the last bank, so they're there while the first
isn't, and they're why drawing a screen has to happen with the NMI off (inside `draw-screen`).

**To give screens something new** (music, say), add a field to `room/layout`, its value to
`room/details`, and code that reads it with `room/at`.

What runs out next is RAM: every enemy in the world has 8 bytes of it, wherever the player is, and
there's room for about 38 more of them.

## The cave

A hole in the sand by the ditch in `:field-right` leads down into the cave, a
side-on level four screens wide that scrolls as you run (`poco/cave.cljc`,
drawn as text like a screen). Left and Right run, A jumps (hold it for a higher
jump), and the door at the far end leads back out. Wooden ledges (`-`) can be
jumped up through; falling into a pit costs a heart, and the cave starts again.

There are coins (`*`) to pick up: a count of them is in the black bar, and a
coin stays picked up, though the count is only for now (nothing spends it). And
beetles (`b`) that walk to and fro on the floor, turning at walls and edges:
jump on one to squash it (you bounce), but run into one and it costs a heart.
Coins and beetles are a pool of objects (`cartridj.objects`), put out from a
table when the cave starts; the beetle's colors are in the guests' sprite palette,
which the cave has no use for otherwise, and the coins use the player's colors.

It's a state of its own (`:cave` in `core.cljc`) made from the toolkit's
platform pieces: `cartridj.platformer` for the running and jumping,
`rt/level` and `rt/follow` for the scrolling. The player is drawn with the
same pictures as in the world (the right-facing side-on ones, mirrored for the
left), and the hearts stay in the black bar. To change the cave, change
`rows` in `poco/cave.cljc`; its blocks (`:rock`, `:ledge`) and colors (the
`:cave` palette set) are in `tiles.edn` and `palettes.edn`, and the beetle and
coin drawings are in `art.cljc`.

## Changing the art

Where each picture lives, and how it gets into the game:

| What | Where | After changing it |
|---|---|---|
| The player, enemies, explosion, people (16x32 each, one PNG a frame) | `resources/assets/sprites/player`, `enemies`, `effects`, `npcs` (Aseprite files `.ase` beside them); which picture is which: `poses.edn` in each | `clojure -T:build import` |
| The ground, trees, doors, rock, ledges... (16x16 blocks) | `resources/assets/tiles/outdoors.png`, a sheet of cells; `tiles.edn` says which cell is which block (a few are drawn in `tiles.edn` as text) | `clojure -T:build tiles` |
| The cave's beetle and coins | `resources/assets/sprites/cave/`: `beetle.png` (two 16x8 pictures side by side), `coin.png` (8x16), `coin-icon.png` (8x8); `creatures.edn` says which is which | `clojure -T:build tiles` |
| Colors | `resources/assets/palettes.edn` (names for sets of three colors) | rebuild |
| Music | `resources/assets/music/*.mid` | `clojure -T:build music` |

Draw with exactly the palette's colors (the NES palette of Aseprite and LibreSprite has them all) or leave
a pixel transparent: nothing is repainted for you, and a color that isn't one of the palette's is an error
that says where. The beetle uses the palette `:beetle` and the coin and counter `:coin` (both in `palettes.edn`). The beetle's
three colors can be anything; the coin's have to be the player's (one of the sprite palettes in `sprites.edn`), because
the cave has only one palette of its own to give. Then rebuild with `clojure -T:build rom`.

Make a *new* picture the same way: add a cell or a file, name it in `tiles.edn` or `creatures.edn`, and use its
name in `art.cljc`.

## How the cave feels

Running and jumping in the cave follow Super Mario Bros.' numbers, which the
community has worked out from the game's program (`cartridj.platformer/smb1`).
D-pad left and right walk, **B runs**, **A jumps**.

| | Number | In the cave |
|---|---|---|
| Walking speed, and how quickly they get to it and stop | 1.4 pixels a frame, reached in 5 frames and coasted down from in 5 | `pace-speeds` (a speed per frame of getting going: `[1.4]` is no inertia) |
| How fast the legs go | a step every 6.4 frames | `stride` (32nds of a step a frame) |
| How long the player stands still, swinging the stick | 6 frames | `swing-frames` |
| How long B has to be held, for letting go to swing again | 16 frames | `hold-frames` |
| The sword's slash: how far it hits in front, and how long it takes | 24 pixels, 12 frames | `sword-reach`, `slash-frames-each` (5 pictures of 2, after `raise-frames`) |
| Running speed (B held) | 2.5 | `:run-speed` |
| Speeding up | 0.037 walking, 0.056 running (a frame, every frame) | `:walk-accel`, `:run-accel` |
| Slowing down, nothing held | 0.051, on the ground only | `:friction` |
| Skidding (push the other way) | 0.10, twice as hard | `:skid` |
| A jump | starts at 4 pixels a frame up, 5 if you were going fast | `:jumps` |
| Gravity going up, A held | 0.125 (0.156 at speed): light | `:jumps` `:gravity` |
| Gravity otherwise | 0.44 (0.56 at speed): heavy, so you come down faster than you go up | `:jumps` `:fall-gravity` |
| Fastest fall | 4 | `:max-fall` |

A tap on A is a hop; holding it is a leap of about four blocks standing and five at a run. In the
air there's no friction, and you can steer, but not faster than you jumped: a jump from a
walk can't be steered up to a run.

To tune it, change the numbers in `cave-physics` in `core.cljc`; for example
`(merge platformer/smb1 {:run-speed 3 :skid 0.2})`, or a whole new jump kind in `:jumps`.
`cave-bounce` is how high you go after jumping on a beetle. (Speeds are kept to
1/256 of a pixel, so the walking acceleration is 0.035, not 0.037.)
