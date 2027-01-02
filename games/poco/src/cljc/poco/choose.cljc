(ns poco.choose
  "The screen where you choose who to play as: the four players side by side on a stage,
  with a red curtain round them and an arrow over the one that's picked (after Super
  Mario Bros. 2's).

  Who they are is in resources/assets/players.edn: a name and three colors each. They
  share one drawing, so here each has a sprite palette to themselves, all four of them.
  Everywhere else the one who was picked has the player's palette (poco.art/player-slot), and
  the others are the rest of the game's. This is the layout; the code is in poco.core."
  (:require [cartridj.palette :as palette]
            [cartridj.screen :as screen]
            [cartridj.tileset :as tileset]
            [poco.art :as art]
            [poco.util :as util]))

(def players
  "Who you can play as, checked: [{:id :name :colors [dark shirt skin]} ...]."
  (let [players (util/inline-edn-resource "assets/players.edn")]
    (when-not (= 4 (count players))
      (throw (ex-info (str "players.edn has " (count players) " players: there have to be 4, a sprite palette each") {})))
    (vec (for [{:keys [name colors] :as player} players]
           (do (when-not (re-matches #"[A-Z]{1,5}" name)
                 (throw (ex-info (str "players.edn: " (pr-str name) " isn't a name in capitals, of 1 to 5 letters") {})))
               (when-not (= 3 (count colors))
                 (throw (ex-info (str "players.edn: " name " has " (count colors) " colors, not 3 (dark, shirt and skin)") {})))
               (update player :colors #(mapv palette/color %)))))))

(def sprite-colors
  "The four sprite palettes while choosing, a player's in each: 16 bytes, the first of each
  four the backdrop's. Player n's three are at 4n + 1."
  (vec (mapcat #(cons 0x0F (:colors %)) players)))

(def lasting-colors
  "The colors of the sprite palette after the player's (the hearts' and coins'), which has to be put
  back after choosing. The two after that are loaded by the screens that use them."
  (vec (second (:palettes art/art))))

(def middles
  "How far across the middle of each player is, in pixels. Not quite evenly spaced: a name is
  whole tiles, so one with an even number of letters can only be centered on a multiple of 8, and
  an odd one halfway between."
  (mapv (fn [x {:keys [name]}] (if (even? (count name)) (- x 4) x))
        [60 108 156 196]
        players))

(def player-xs "The left of each player's picture." (mapv #(- % 8) middles))
(def player-y "The top of them all: their feet are on the front of the stage." 134)
(def arrow-y "The top of the arrow, when it's up." 108)

(def arrow
  "The arrow's pieces (see rt/metasprite), 16x16: the left half's tiles, and their mirror images.
  It's in the first player's palette."
  (let [top (tileset/tile art/sprite-tiles :arrow)
        bottom (inc top)]
    [[top 0 0 0] [top 8 0 0x40] [bottom 0 8 0] [bottom 8 8 0x40]]))

(def screen-data
  "The curtain, the stage and the words."
  (let [numbers (art/block-in (:tiles art/tiles))
        blocks (art/metatiles-in :stage)
        block (fn [id] {:tiles (numbers id) :palette (:palette (blocks id))})]
    (screen/screen
     {:metatiles (into {:dark {:tiles [0 0 0 0] :palette 1}}
                       (map (juxt identity block))
                       art/stage-blocks)
      :legend {\. :dark, \^ :curtain-top, \( :swag-left, \) :swag-right
               \c :curtain, \[ :curtain-left-edge, \] :curtain-right-edge, \= :stage}
      :rows ["^^^^^^^^^^^^^^^^"
             "()()()()()()()()"
             "c[............]c"
             "c[............]c"
             "c[............]c"
             "c[............]c"
             "c[............]c"
             "c[............]c"
             "c[............]c"
             "c[............]c"
             "c[============]c"
             "c[............]c"
             "c[............]c"
             "c[............]c"
             "c[............]c"]
      :font-base (tileset/tile art/tiles :font)
      :text (into [[6 8 "PLEASE SELECT PLAYER"]]
                  (for [[x {:keys [name]}] (map vector middles players)]
                    [(quot (- x (* 4 (count name))) 8) 23 name]))})))
