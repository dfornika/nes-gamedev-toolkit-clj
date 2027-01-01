(ns shroomie.pictures
  "The sprites' tiles and colors, and drawing them.

  Every picture is 16x16, two tiles by two, and has a number (`picture`): mushroom.aseprite's
  are first, so they're its frames from 0. The tiles start with the digits, for counting acorns."
  (:require [cartridj.chr :as chr]
            [cartridj.font :as font]
            [cartridj.palette :as palette]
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

(def ^:private first-picture
  (zipmap characters (reductions + 0 (map #(count (:frames (art/characters %))) characters))))

(defn picture
  "The number of a character's picture: the `i`th of those tagged `tag`."
  ([character] (first-picture character))
  ([character tag i] (+ (first-picture character) (first (get-in art/characters [character :tags tag])) i)))

(def ^:private frames (mapcat #(:frames (art/characters %)) characters))

(def ^:private picture-tiles (vec (for [f frames, t (:tiles f)] (+ t (count digits)))))

(def ^:private picture-flips (vec (mapcat :flips frames)))

(def tables
  "Four bytes for each picture, in both."
  {:picture-tiles picture-tiles
   :picture-flips picture-flips})

(def variables
  "What `draw-picture` is to draw (and two it works out)."
  [[:draw {:left :u8 :right :u8 :y :u8 :picture :u8 :palette :u8 :flip :u8}]])

(def draw-picture
  (sub/sub
   :draw-picture
   "Draw picture :draw/picture at :rt/sx across the screen and :draw/y down it, in
  palette :draw/palette; flipped left to right if :draw/flip is $40 and not 0: then each
  sprite is, and the left ones and right ones change places. If nearly all the sprites are used, it's not
  drawn: so draw what matters most first. Uses A, X and Y."
   [[:lda :draw/flip]
    (gen/if-flag :zero
      [(gen/move :draw/left :rt/sx)
       [:clc] [:adc [:imm 8]] [:sta :draw/right]]
      [(gen/move :draw/right :rt/sx)
       [:clc] [:adc [:imm 8]] [:sta :draw/left]])
    ;; on a tall level the picture can start below 0; and the PPU draws a sprite a line below the y it's given
    [:lda :draw/y] [:clc] [:sbc :tall/fine] [:sta :draw/y]
    [:cmp [:imm 0xEF]]
    (gen/when-flag :carry [:rts])          ; off the top or the bottom
    [:lda :draw/picture] [:asl :a] [:asl :a] [:tay]
    [:ldx :rt/oam-next]
    [:cpx [:imm 240]]
    (gen/when-flag :carry [:rts])          ; there are 64 sprites, and no more
    (for [[i [side dy]] (map-indexed vector [[:draw/left 0] [:draw/right 0] [:draw/left 8] [:draw/right 8]])
          :let [at (fn [field] [:+ :oam (+ (* 4 i) field)])]]
      [[:lda :draw/y] (when (pos? dy) [[:clc] [:adc [:imm dy]]]) [:sta (at 0) :x]
       [:lda [:+ :picture-tiles i] :y] [:sta (at 1) :x]
       [:lda [:+ :picture-flips i] :y] [:eor :draw/flip] [:ora :draw/palette] [:sta (at 2) :x]
       [:lda side] [:sta (at 3) :x]])
    [:txa] [:clc] [:adc [:imm 16]] [:sta :rt/oam-next]]))
