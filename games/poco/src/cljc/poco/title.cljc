(ns poco.title
  "The title: the name of the game over the mountains and a street, and the four players, who walk
  in along the sidewalk.

  The picture is painted in resources/assets/title (build-title.lua, title.aseprite), and made into
  tiles by `clojure -T:build title`. It has a set of tiles and colors of its own. This is the
  layout; the code is in poco.core."
  (:require [cartridj.chr :as chr]
            [cartridj.font :as font]
            [cartridj.screen :as screen]
            [poco.choose :as choose]
            [poco.util :as util]))

(def ^:private picture (util/inline-edn-resource "assets/title/title-tiles.edn"))

(def words "PRESS START")
(def words-at "Column and row, in tiles: it's on the road." [10 27])

(def ^:private letters (vec (sort (disj (set words) \space))))

(defn- on-the-road
  "A letter of the font, in the first color of its palette on the last: cream, on the dark road."
  [letter]
  (let [tile (nth font/tiles (font/tile-of letter))]
    (into (vec (repeat 8 0xFF))
          (map (fn [a b] (bit-xor 0xFF (bit-or a b))) (take 8 tile) (drop 8 tile)))))

(def tiles
  "The picture's tiles, and then the letters'."
  (into (mapv chr/tile (:tiles picture)) (map on-the-road) letters))

(when (> (count tiles) 256)
  (throw (ex-info (str "The title has " (count tiles) " tiles, and there's room for 256: make :max-tiles in title.edn smaller") {})))

(def ^:private cell (let [[c r] words-at] (+ (* 32 r) c)))

(def without-words "The tiles that are in the picture where the words go." (subvec (:grid picture) cell (+ cell (count words))))

(def with-words
  "The tiles of the words, for the same place."
  (let [number (zipmap letters (iterate inc (count (:tiles picture))))]
    (mapv (fn [ch road] (number ch road)) words without-words)))

(def screen-data
  "(It's kept in a bank of its own: poco.core draws it with rt/banked-background.)"
  (assoc (screen/from-tiles {:grid (reduce (fn [grid [i tile]] (assoc grid (+ cell i) tile))
                                           (:grid picture)
                                           (map-indexed vector with-words))
                             :block-palettes (:block-palettes picture)
                             :solid (vec (repeat 15 "................"))})
         :bank :title-picture))

(def colors
  "All 32: the picture's, and a sprite palette for each player, as in poco.choose."
  (let [{:keys [backdrop palettes]} picture]
    (vec (mapcat #(cons backdrop %) (concat palettes (map :colors choose/players))))))

(def gleam
  "The color of the big letters' front, a step every 4 frames: now and then, a flash goes over them."
  (let [yellow (get-in picture [:palettes 0 0])]
    (into [0x38 0x30 0x30 0x38] (repeat 60 yellow))))

(def player-xs "Where the players stop, across." [60 100 140 180])
(def player-y "The top of them: their feet are on the sidewalk." 180)
(def way-in "How far they walk to get there, in pixels, a pixel a frame." 192)
(def last-x "The furthest right a player's drawn: past this, the right half of them would be at the left of the screen." 248)
