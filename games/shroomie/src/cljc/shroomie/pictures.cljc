(ns shroomie.pictures
  "The sprites' tiles and colors, and drawing them.

  Every picture is 16x16, two tiles by two, and has a number (`picture`): mushroom.aseprite's
  are first, so they're its frames from 0. The tiles start with the digits, for counting acorns."
  (:require [cartridj.chr :as chr]
            [cartridj.font :as font]
            [cartridj.palette :as palette]
            [cartridj.pictures :as pictures]
            [shroomie.art :as art]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(def palettes
  (palette/palettes
   {:backdrop art/backdrop
    :background (mapv second art/background-palettes)
    :sprites [(:mushroom art/sprite-palettes)
              (assoc (:mushroom art/sprite-palettes) 1 0x11)      ; the second mushroom: blue for red
              (:acorn art/sprite-palettes)                        ; acorns, bees and the count
              (:beetle art/sprite-palettes)]}))

(def ^:private digits
  (vec (for [tile (subvec (vec font/tiles) (font/tile-of \0) (inc (font/tile-of \9)))
             :let [drawn (map bit-or (take 8 tile) (drop 8 tile))]]
         (vec (concat drawn drawn)))))     ; in color 3, the lightest

(def spore "The number of a tile with a dot in it, for the title." (+ (count digits) (count art/sprite-tiles)))

(def chip "The number of a tile with a bit of brick in it." (inc spore))

(def sprite-tiles
  (conj (into digits (map chr/tile) art/sprite-tiles)
        (chr/tile ["........" "........" "...33..." "..3333.." "..3333.." "...33..." "........" "........"])
        (chr/tile ["........" "..1111.." ".133331." ".1333221" ".1332221" "..11111." "........" "........"])))

(def ^:private characters [:mushroom :acorn :beetle :bee :fungus :key :bat :bed])

(def ^:private numbered (pictures/characters :picture art/characters characters (count digits)))

(def picture
  "The number of a character's picture: the first, or the `i`th of those tagged `tag`."
  (partial pictures/number numbered))

(def tables (:tables numbered))

(def variables
  "What `draw-picture` is to draw (and two it works out)."
  [[:draw {:left :u8 :right :u8 :y :u8 :picture :u8 :palette :u8 :flip :u8}]])

(def draw-picture
  (sub/sub
   :draw-picture
   "Draw picture :draw/picture at :rt/sx across the screen and :draw/y down it, in
  palette :draw/palette; flipped left to right if :draw/flip is $40 and not 0: then each
  sprite is, and the left ones and right ones change places. If the sprites are all used, it's not
  drawn: so draw what matters most first. Uses A, X and Y."
   [;; on a tall level the picture can start below 0; and the PPU draws a sprite a line below the y it's given
    [:lda :draw/y] [:clc] [:sbc :tall/fine] [:sta :draw/y]
    [:cmp [:imm 0xEF]]
    (gen/when-flag :carry [:rts])          ; off the top or the bottom
    (pictures/draw-16x16 :picture {:x :rt/sx :y :draw/y :picture :draw/picture :palette :draw/palette :flip :draw/flip
                                   :left :draw/left :right :draw/right})]))
