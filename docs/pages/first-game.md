# Your first game

This is a whole game in one file: a ball in a room. The D-pad moves it, and A
makes a sound.

![A ball in a brick room, with the words HELLO NES!](../images/my-game.png)

## Set it up

From the top of the repository, make a folder for it:

```bash
mkdir -p games/my-game/src/cljc/my_game
```

Create `games/my-game/deps.edn`, which points at the two libraries:

```edn
{:paths ["src/cljc"]
 :deps {io.github.dfornika/zeropage {:local/root "../../libs/zeropage"}
        io.github.dfornika/cartridj {:local/root "../../libs/cartridj"}}}
```

The rest goes in `games/my-game/src/cljc/my_game/core.cljc`, a piece at a time.

## Variables

Everything that changes while the game runs is a variable. You say its name and
type, and the toolkit chooses where in the NES's 2 KB of memory it goes.

```clojure
(ns my-game.core
  (:require [zeropage.gen :as gen]
            [cartridj.font :as font]
            [cartridj.palette :as palette]
            [cartridj.runtime :as rt]
            [cartridj.screen :as screen]
            [cartridj.sound :as sound]
            [cartridj.tileset :as tileset]))

;; Variables. The allocator picks their addresses.
(def variables
  [[:ball {:x :u8.8 :y :u8.8}]])       ; a whole number and a fraction
```

`:u8.8` is a whole number with a fraction, so the ball can move by parts of a
pixel. In code its parts are called `:ball/x` and `:ball/y`.

## Pictures and colors

The NES draws everything from tiles, 8 by 8 pixels. A tile has no colors of its
own. Each pixel is a number from 1 to 3 that picks from a palette, or `.` for
see-through.

```clojure
;; Pictures. Each digit picks one of a palette's three colors.
(def ball
  ["..1111.."
   ".122221."
   "12332221"
   "12322221"
   "12222221"
   "12222221"
   ".122221."
   "..1111.."])

(def brick
  ["1111111111111111"
   "1222222212222222"
   "1222222212222222"
   "1222222212222222"
   "1111111111111111"
   "2222122222221222"
   "2222122222221222"
   "2222122222221222"
   "1111111111111111"
   "1222222212222222"
   "1222222212222222"
   "1222222212222222"
   "1111111111111111"
   "2222122222221222"
   "2222122222221222"
   "2222122222221222"])

(def tiles
  (tileset/tileset [[:font  font/tiles]  ; first, so tile 0 is a blank
                    [:ball  ball]
                    [:brick brick]]))

(def palettes
  (palette/palettes
   {:backdrop   :dark-blue
    :background [[:white :light-gray :gray]     ; 0: text
                 [:black :dark-rose :rose]]     ; 1: bricks
    :sprites    [[:black :orange :white]]}))    ; 0: the ball
```

There are four palettes for the background and four for sprites, with three
colors each, plus one backdrop color. The colors have [names](cartridj.md#colors).

## The room

A screen is drawn as text too. Each character is a block of 16 by 16 pixels.

```clojure
;; The background: 16 blocks across, 15 down.
(def room
  (screen/screen
   {:metatiles {:floor {:tiles [0 0 0 0] :palette 0}
                :brick {:tiles (tileset/block tiles :brick) :palette 1}}
    :legend {\. :floor, \# :brick}
    :rows ["................"
           "################"
           "#..............#"
           "#..............#"
           "#..............#"
           "#..............#"
           "#..............#"
           "#..............#"
           "#..............#"
           "#..............#"
           "#..............#"
           "#..............#"
           "#..............#"
           "################"
           "................"]
    :text [[11 6 "HELLO NES!"]]}))      ; column, row (in 8x8 tiles)
```

## What happens

A game is a set of *states*, such as a title screen or playing, and it's in one
at a time. This one has a single state. Its `:enter` code runs once on arriving,
and its `:update` code runs every frame, 60 times a second.

```clojure
;; What happens each frame.
(def speed [:imm (gen/fixed 1.5)])      ; pixels a frame

(def bounce {:channel :pulse1 :hz 330 :duty 2 :decay 3})

(def playing
  {:enter  [(rt/draw-screen (rt/background :room))
            (gen/move16 :ball/x [:imm (gen/fixed 124)])
            (gen/move16 :ball/y [:imm (gen/fixed 116)])]
   :update [(rt/when-held :right (gen/add16 :ball/x speed))
            (rt/when-held :left  (gen/sub16 :ball/x speed))
            (rt/when-held :down  (gen/add16 :ball/y speed))
            (rt/when-held :up    (gen/sub16 :ball/y speed))
            (gen/clamp-fixed :ball/x 16 232)
            (gen/clamp-fixed :ball/y 32 200)
            (rt/when-pressed :a (sound/play bounce))
            (rt/metasprite (gen/whole :ball/x) (gen/whole :ball/y)
                           (tileset/sprites tiles :ball 0))]})
```

`add16` adds to a two-byte number like the ball's position, `clamp-fixed` keeps
it inside the walls, and `metasprite` draws the ball.

## Put it together

`program` adds what every NES game needs: start-up code, reading the
controller, and drawing at the right moment.

```clojure
(defn build []
  (rt/program
   {:name      "my-game.nes"
    :variables variables
    :tiles     (:tiles tiles)
    :palettes  palettes
    :screens   {:room room}
    :initial   :playing
    :states    [[:playing playing]]}))
```

Last, a function to save the result as a file:

```clojure
#?(:clj
   (defn save
     "Write the game to my-game.nes: clojure -X my-game.core/save"
     [_]
     (with-open [out (clojure.java.io/output-stream "my-game.nes")]
       (.write out (byte-array (map unchecked-byte (:rom (build))))))))
```

## Run it

From `games/my-game`:

```bash
clojure -X my-game.core/save
```

Open `my-game.nes` in an emulator, and move the ball about.

## Things to try

- Change `speed`, or the sound's `:hz`.
- Draw something better than a ball. Pictures can be any multiple of 8 pixels
  wide and tall.
- Add a title screen: another screen, another state, and
  `(rt/when-pressed :start (rt/transition :playing))`.
- Read [Catch the Stars](https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/catch/src/cljc/catch/core.cljc),
  which adds an enemy, a score and a game over.

To [edit it while it runs](getting-started.md#live-coding-in-the-browser), add
the game to `games/deps.edn` and to the `:require` in
`games/dev/cartridj/live.cljs`, next to the others.
