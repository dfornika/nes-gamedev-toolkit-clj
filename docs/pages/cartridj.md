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
block in your screens.

## Sound and music

A sound effect is a map:

```clojure
(def jump {:channel :pulse1 :hz 220 :duty 2 :decay 3
           :sweep {:period 2 :shift 3 :up? true}})

(sound/play jump)
```

A tune is a list of notes, each with a length in frames (60 is about a second).
Give them to the runtime as `:songs {:theme [[:c4 30] [:e4 30] [:rest 10]]}` and
start one with `(rt/play-song :theme)`. Music plays on the triangle channel, one
note at a time. [`asset-tools.midi`](reference/asset-tools.midi.html) can make such a
list from a MIDI file.

## Art from a pixel editor

You don't have to type your art as text. A separate library, `libs/asset-tools`,
reads image files, when you run it, and writes data that the game is built from:

| Namespace | For |
| --- | --- |
| [`asset-tools.sprites`](reference/asset-tools.sprites.html) | Characters, one PNG for each picture |
| [`asset-tools.sheets`](reference/asset-tools.sheets.html) | A PNG with a grid of tiles |
| [`asset-tools.pictures`](reference/asset-tools.pictures.html) | Something big drawn freehand, cut into blocks for you |
| [`asset-tools.ase`](reference/asset-tools.ase.html) | Reading Aseprite and LibreSprite files directly |

If a picture uses more colors than the NES can show there, you get an error that
says where. Your art isn't repainted unless you ask.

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

## Cartridges

By default a game has 16 KB for its program. `:prg-size 32768` doubles that. For
more, `:mapper :mmc1` builds a cartridge with switchable banks, as many later
NES games had.
