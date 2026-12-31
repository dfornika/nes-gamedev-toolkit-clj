(ns poco.cave
  "The cave: a side-on level, four screens wide, that scrolls as the player
  runs through it. It's reached by a door in the world (`:to :cave`, see
  poco.world) and left by the door at its far end, which puts the player
  back at `world/cave-mouth`.

  Drawn as text, like a screen, but 64 characters wide, and seen from the
  side, so what's solid is what you stand on:

    #  rock (solid)       -  a ledge: jump up through it, land on it
    d  the door out       .  empty (black)
    B  the black bar at the top, for the hearts: the whole first row
    *  a coin (empty, with a coin in it)    b  a beetle, on the floor
  Coins are picked up by touching them, and stay picked up. Beetles walk to and
fro on what they stand on, turning at walls and edges; jump on one to squash
it, but run into one and it costs a heart.

Gaps in the floor are pits: fall in and it costs a heart, and the cave
  starts again. The ceiling is the second row."
  (:require [cartridj.objects :as objects]
            [cartridj.screen :as screen]
            [poco.art :as art]))

(def legend
  {\# :rock, \- :ledge, \d :door, \. :void, \B :bar, \* :void, \b :void})

(def rows
  ["BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB"
   "################################################################"
   "#.....##............#............##............#.......#......##"
   "#................................##...........................##"
   "#.............................................................##"
   "#.............................................................##"
   "#.............................................................##"
   "#..............**.............................................##"
   "#.............----......................***........**.........##"
   "#.........**..........................-------.....####........##"
   "#........----...................#.............................##"
   "#.....................***......##.............................##"
   "#.....***...b...............b.###...b..........b.......b..*.d.##"
   "######################...###############...#####################"
   "######################...###############...#####################"])

(def start
  "Where the player begins: the left of their picture and the top of it (16x32), in pixels."
  {:x 24 :y 176})

(def ^:private blocks "The blocks the cave uses." (vec (distinct (map legend (apply str rows)))))

(def tiles "The cave's own set of tiles." (art/tile-set blocks))

(def metatiles
  "The blocks the cave uses, colored by its palette set (:cave in tiles.edn)."
  (let [all (art/metatiles-in :cave)
        numbers (art/block-in tiles)]
    (into {} (for [id blocks]
               [id (assoc (dissoc (all id) :palette-name) :tiles (numbers id))]))))

(def level
  "The cave as cartridj.screen/level makes it."
  (screen/level {:metatiles metatiles :legend legend :rows rows}))

(def things
  "The coins and beetles, [[type x y] ...] (see cartridj.objects/placements),
  with x and y the top left of their 16x16 block, less where the creature
  or coin sits in it: a thing's place is where the player's top left would
  be if their middle were at the thing's, so that being close is the same
  as touching (the player is 16x32: their middle is 8 across and 16 down
  from their top left). A coin is 8x16 in the middle of its block; a beetle
  is 16x8 at the bottom of its."
  (vec (for [[type x y] (objects/in-drawing rows {\* :coin \b :beetle})]
         [type x (case type :coin (- y 8) :beetle (- y 4))])))
