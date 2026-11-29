(ns poco.cave
  "The cave: a side-on level, four screens wide, that scrolls as the player
  runs through it. It's reached by a door in the world (`:to :cave`, see
  poco.world) and left by the door at its far end, which puts the player
  back at `world/cave-mouth`.

  Drawn as text, like a room, but 64 characters wide, and seen from the
  side, so what's solid is what you stand on:

    #  rock (solid)       -  a ledge: jump up through it, land on it
    d  the door out       .  empty (black)
    B  the black bar at the top, for the hearts: the whole first row

  Gaps in the floor are pits: fall in and it costs a heart, and the cave
  starts again. The ceiling is the second row."
  (:require [cartridj.screen :as screen]
            [poco.art :as art]))

(def legend
  {\# :rock, \- :ledge, \d :door, \. :void, \B :bar})

(def rows
  ["BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB"
   "################################################################"
   "#.....##............#............##............#.......#......##"
   "#................................##...........................##"
   "#.............................................................##"
   "#.............................................................##"
   "#.............................................................##"
   "#.............................................................##"
   "#.............----............................................##"
   "#.....................................-------.....####........##"
   "#........----...................#.............................##"
   "#..............................##.............................##"
   "#.............................###...........................d.##"
   "######################...###############...#####################"
   "######################...###############...#####################"])

(def start
  "Where the player begins: the left of their picture and the top of it (16x32), in pixels."
  {:x 24 :y 176})

(def metatiles
  "The blocks the cave uses, colored by its palette set (:cave in tiles.edn)."
  (let [all (art/metatiles-in :cave)]
    (into {} (for [id (distinct (map legend (apply str rows)))]
               [id (dissoc (all id) :palette-name)]))))

(def level
  "The cave as cartridj.screen/level makes it."
  (screen/level {:metatiles metatiles :legend legend :rows rows}))
