# Building a game

The cartridj library has the parts of an NES game. This page goes through them;
[Your first game](first-game.md) puts them together.

## Memory

Variables are declared as data. The allocator puts the small ones in the *zero
page*, the first 256 bytes, which the processor reaches fastest.

```clojure
[[:score   :u16]
 [:player  {:x :u8.8, :y :u8.8}]
 [:enemies [:soa 8 {:x :u8, :y :u8, :hp :u8}]]]
```

`:soa` is for several things of the same kind. It keeps all the x's together,
then all the y's, so enemy number X's position is one instruction away:
`[:lda :enemies/x :x]`. All the types are in
[`cartridj.memory`](reference/cartridj.memory.html).

## Tiles

[`cartridj.tileset`](reference/cartridj.tileset.html) gives your drawings names,
so you never count tile numbers. There's room for 256 tiles, or 256 each for
sprites and background if you use `:sprite-tiles`. A small
[font](reference/cartridj.font.html) is included. It has capital letters, digits
and a little punctuation.

## Colors

The NES has a fixed set of 64 colors.
[`cartridj.palette`](reference/cartridj.palette.html) names them: `:red`,
`:dark-red`, `:light-red`, `:pale-red`, and so on round the color wheel.

On the background, a palette applies to a whole 16 by 16 block, which is why
screens are drawn in blocks of that size.

## Screens and levels

[`cartridj.screen`](reference/cartridj.screen.html) makes a background from
rows of text: `screen` for one that fills the television, 16 blocks by 15, and
`level` for one that scrolls sideways. A block can also say what it's like to
touch: solid, a platform you can jump up through, or a ladder.

## The runtime

[`cartridj.runtime`](reference/cartridj.runtime.html) is the part that's the
same in every game. You describe states, and code asks to move between them:

```clojure
(rt/when-pressed :start (rt/transition :playing))
```

The NES can only change the background in the short gap between frames. The
runtime handles that for you. Use `queue` to change a few tiles while the game
runs, and `draw-screen` to replace the whole background.

## Things that come and go

There's no asking for more memory on an NES. An
[object pool](reference/cartridj.objects.html) sets aside room for the most
coins, bullets or enemies you'll have at once, and reuses it.

## Platform games

[`cartridj.platformer`](reference/cartridj.platformer.html) does falling,
landing, jumping, walls, one-way platforms and ladders, using the kinds of
block in your screens. It has enemies that walk to and fro too (`walk`), and landing on
them (`when-landing-on` and `bounce`).

## Sound and music

A sound effect is a map:

```clojure
(def jump {:channel :pulse1 :hz 220 :duty 2 :decay 3
           :sweep {:period 2 :shift 3 :up? true}})

(sound/play jump)
```

A simple tune is a list of notes, each with a length in frames (60 is about a second).
Give them to the runtime as `:songs {:theme [[:c4 30] [:e4 30] [:rest 10]]}` and
start one with `(rt/play-song :theme)`. It plays on the triangle channel, one
note at a time. [`asset-tools.midi`](reference/asset-tools.midi.html) can make such a
list from a MIDI file.

A song can also have four parts, two pulse channels, the triangle and drums, with a
tempo, instruments and patterns that repeat:

```clojure
{:tempo 120
 :instruments {:lead {:duty 1 :volume [12 10 9 8]}
               :bass {}
               :kick {:drum [[12 15] [14 9] [15 4]]}}
 :patterns {:verse {:pulse1   [:lead [:e4 2] [:g4 2] [:a4 4]]
                    :triangle [:bass [:a2 4] [:e2 4]]
                    :noise    [[:kick 4] [:kick 4]]}}
 :order [:verse]}
```

[`cartridj.music`](reference/cartridj.music.html) has the details. In a game with
a song in parts, play sound effects with `(music/play-effect jump)` instead of
`sound/play`. The effect borrows its channel from the music, which carries on
underneath and takes the channel back when the effect's over.

## Art from a pixel editor

You don't have to type your art as text. A separate library, `libs/asset-tools`,
reads image files, when you run it, and writes data that the game is built from:

| Namespace | For |
| --- | --- |
| [`asset-tools.animations`](reference/asset-tools.animations.html) | Animated characters, from one Aseprite file each (with its tags and timing) or a sheet of frames |
| [`asset-tools.sprites`](reference/asset-tools.sprites.html) | Characters, one PNG for each picture |
| [`asset-tools.blocks`](reference/asset-tools.blocks.html) | A sheet of background blocks, a text file that says which are solid, and maps drawn with them as text |
| [`asset-tools.sheets`](reference/asset-tools.sheets.html) | A PNG with a grid of tiles |
| [`asset-tools.pictures`](reference/asset-tools.pictures.html) | Something big drawn freehand, cut into blocks for you |
| [`asset-tools.ase`](reference/asset-tools.ase.html) | Reading Aseprite and LibreSprite files directly |

If a picture uses more colors than the NES can show there, you get an error that
says where. Your art isn't repainted unless you ask.

To see everything that's in the way at once, without changing anything, check a picture or
a whole folder. It lists the colors that aren't the NES's, tiles with too many colors, and
animation tags that overlap, and `:out` draws every frame with the bad tiles boxed in red.
In `libs/asset-tools`:

```bash
clojure -X:check :in '"../../resources/assets"' :out '"target/check.png"'
```

Add `:swap '{0x15 0x11}'` to see it with one color changed for another: a second player, say.

For art that wasn't drawn for the NES,
[`asset-tools.convert`](reference/asset-tools.convert.html) finds palettes that suit a
picture and repaints it in them, as a first draft for you to clean up in a pixel
editor. The importers above take the result as it is. In `libs/asset-tools`:

```bash
clojure -X:convert :in '"house.png"' :out '"target/convert/house"'
```

Three settings make a big picture take fewer tiles. A background has room for 256
different ones:

| Setting | What it does |
| --- | --- |
| `:scale 0.5` | Makes the picture smaller first. Half the size is about a quarter of the tiles |
| `:merge 0.1` | Makes tiles that look nearly alike the same. 0.05 is hard to see, 0.1 costs some detail, 0.2 is rough |
| `:max-tiles 128` | Merges the most alike tiles first, until there are this many |

It also writes a before and after picture, and lists the blocks that changed
most. Check the art's license first: a converted picture is still its artist's.

`clojure -X:convert-sprites` does the same for every frame of an animated character at
once, with a palette for each 8x8 tile, as sprites can have. Shroomie's raccoon and squirrel are
made that way, from detailed ones twice the size: `resources/assets/detailed/finish-raccoon.lua`
has the command.

## Cartridges

By default a game has 16 KB for its program. `:prg-size 32768` doubles that. For
more, `:mapper` builds a cartridge with a chip that switches banks, as many later
NES games had:

| | `:mmc1` | `:mmc3` |
| --- | --- | --- |
| Program | 32 KB | 32 KB |
| Extra banks for tables (`:bank-tables`) | 16 KB each, up to 14 | 8 KB each, up to 60 |
| Background tile sets (`:tile-banks`) | Yes | Yes, or 1 or 2 KB at a time with `cartridj.mmc3/switch-tiles` |
| A sky that scrolls by itself (`:split`) | No | Yes |

Screens and levels can go in banks too, which leaves the program's 32 KB for code. Give one a
`:bank` (`(assoc a-screen :bank :pictures)`: any name, and several can share one until it's full). Then
draw the screen with `rt/banked-background`, or start the level with `rt/banked-level`, which copies it to
the cartridge's RAM and runs it from there. For an `:mmc3` cartridge, `:free` in what `rt/program` returns is
how many of the program's bytes are left.

With `:split {:line 64 :x :far/x}`, the lines of a level above line 64 scroll to
your own variable `:far/x` instead of the camera. Set it to half the camera's x
and the sky looks further away. The level's rows up there have to repeat every 32
columns, and the build tells you if they don't.

In an `:mmc3` game, write `(rt/show-tiles :cave :mmc3)` to change tile sets.

`:tall-levels` are for going up instead of along: 16 blocks wide, and up to 240 high. Heights
stay one byte, counted from the top of a window that moves up the level a block at a time, and
your game adds 16 to its heights when it does. `cartridj.tall` explains how, and Shroomie's
second level (`shroomie.climb`) uses it. For several, make them with `cartridj.tall/stack`:
they share 256 rows, and each takes one more than its height. Or give each of them a `:bank`
instead, and start them with `rt/banked-tall-level`: like `rt/banked-level`, it copies the level to
the cartridge's RAM. Then each can be up to 203 high, however many there are, and none
of them takes any of the program's 32 KB. In its bank each takes 40 bytes for every row of the highest one, plus
40. Shroomie's third level
(`shroomie.hollow`) is a stack of rooms, and moves the picture a whole screen at a time. A game can have both kinds of level on an `:mmc3`
cartridge. On the others it can have one kind.

Most MMC3 boards also have 8 KB of RAM. A level up to 240 columns wide can be copied there
when it starts, and then it can change as you play: `rt/changeable-level`, `rt/when-block`,
`rt/change-block` and `rt/redraw-column`. (A level from a bank is there already, so leave out
`rt/changeable-level`. It can be up to 227 columns wide.) Shroomie's cracked bricks (`shroomie.bricks`)
work this way.

Battery saves aren't supported on either chip yet.

## Many pictures

`rt/metasprite` writes out instructions for each picture it draws. When a game has many,
`cartridj.pictures` keeps them as tables instead, and one routine draws any of them by number:

- `pictures/draw` is for pictures of any size. It can turn them round, leave out what's off the sides, and
  flicker one that's too wide for the NES, instead of losing part of it. Poco's people and Shroomie's bosses use it.
- `pictures/draw-16x16` is for small animated characters from
  `asset-tools.animations/characters`. It's quicker, and each can be in any palette.

## Crowds, and changes of color

The NES draws 64 sprites. If a game might ask for more, draw what matters most first and put
`rt/when-room` round the rest: `(rt/when-room 4 (rt/metasprite x y bat))` leaves the bat out when
there's no room, instead of drawing it over the first sprites.

`(rt/load-colors :night-colors)`, inside `rt/draw-screen`, changes all the palettes to those in one of
your `:tables`.
