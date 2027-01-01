(ns shroomie.forest
  "The forest: the background's tiles and blocks, the map and who starts where on it, and
  the title's screen and the last one. All from shroomie.art."
  (:require [cartridj.chr :as chr]
            [cartridj.font :as font]
            [cartridj.objects :as objects]
            [cartridj.screen :as screen]
            [shroomie.art :as art]))

;; ---------------------------------------------------------------------------
;; The background's tiles: the font, then the forest

(defn- add-tiles
  "Number the 8x8 tiles of a 16x16 drawing, adding those `tiles` hasn't got. [tiles numbers]"
  [tiles pixels]
  (reduce (fn [[tiles numbers] tile]
            (let [i (.indexOf #?(:clj ^java.util.List tiles :cljs (to-array tiles)) tile)]
              (if (neg? i)
                [(conj tiles tile) (conj numbers (count tiles))]
                [tiles (conj numbers i)])))
          [tiles []]
          (chr/tiles pixels)))

(def ^:private palette-number
  (into {} (map-indexed (fn [i [n _]] [n i]) art/background-palettes)))

(def ^:private block-name #(keyword (str "block-" %)))

(def ^:private made
  "{:tiles [...] :metatiles {...}} (the font's first tile is blank, and so is the forest's)"
  (reduce (fn [acc [ch {:keys [palette kind pixels]}]]
            (let [[tiles numbers] (add-tiles (:tiles acc) pixels)]
              (-> (assoc acc :tiles tiles)
                  (assoc-in [:metatiles (block-name ch)]
                            {:tiles numbers :palette (palette-number palette) :kind kind}))))
          {:tiles (vec font/tiles)
           :metatiles {:nothing {:tiles [0 0 0 0] :palette (palette-number :leaves)}}}
          (sort-by key art/blocks)))

(def tiles (:tiles made))

(def metatiles (:metatiles made))

(def legend
  (into {\. :nothing \P :nothing \* :nothing \% :nothing \& :nothing \C :nothing \R :nothing}
        (for [ch (keys art/blocks)] [ch (block-name ch)])))

;; ---------------------------------------------------------------------------
;; The map

(def level (screen/level {:metatiles metatiles :legend legend :rows art/rows}))

(def level-width (* 16 (:columns level)))

(def acorns (objects/in-drawing art/rows {\* :acorn}))

(def foes (objects/in-drawing art/rows {\% :beetle \& :bee}))

(defn- the-one
  "Where the map has the only `ch`."
  [ch what]
  (let [[[_ x y] :as found] (objects/in-drawing art/rows {ch :it})]
    (when-not (= 1 (count found))
      (throw (ex-info (str "The map needs one " ch ", for " what "; it has " (count found)) {})))
    {:x x :y y}))

(def start (the-one \P "where Shroomie starts"))

(def checkpoint (the-one \C "where he starts once he's met the raccoon"))

(def arena
  "The camera's place for the raccoon's screen, which has him near the right side."
  (- (:x (the-one \R "the raccoon")) 192))

(def arena-focus "What the camera's looking at then." (+ arena 120))

(def door (:x (the-one \E "the door of his house")))

;; ---------------------------------------------------------------------------
;; Screens that stand still

(defn- clearing
  "A screen of forest, with words in the middle. (Its blocks' palettes have to suit
  the words: color 1 of :leaves is a bright green.)"
  [text]
  (screen/screen
   {:metatiles metatiles :legend legend :text text
    :rows ["ssscdsssssssssss"
           "sssssssssscdssss"
           "wxyzwxyzwxyzwxyz"
           "WXYZWXYZWXYZWXYZ"
           "i..............i"
           "i..............i"
           "i..............i"
           "i..............i"
           "i..............i"
           "i..............i"
           "i..............i"
           "i.op.,.....,op.i"
           "================"
           "################"
           "################"]}))

(def screens
  {:title (clearing [[12 10 "SHROOMIE"] [12 14 "1 PLAYER"] [12 16 "2 PLAYERS"]])
   :won   (clearing [[9 9 "HOME AT LAST!"] [8 12 "ACORNS"] [18 12 (str "OF " (count acorns))] [11 16 "PRESS START"]])})
