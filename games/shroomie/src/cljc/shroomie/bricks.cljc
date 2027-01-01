(ns shroomie.bricks
  "Cracked bricks, which a rolling mushroom goes through.

  The map's in the ROM, where nothing can change (in a bank of its own, which isn't even there most of
  the time), so it's copied to the cartridge's RAM (cartridj.runtime/banked-level), and a smashed brick is rubbed out
  of the copy. Starting again brings them all back."
  (:require [cartridj.mmc3 :as mmc3]
            [cartridj.runtime :as rt]
            [cartridj.screen :as screen]
            [cartridj.sound :as sound]
            [shroomie.forest :as forest]
            [shroomie.pictures :as pictures]
            [shroomie.roofs :as roofs]
            [shroomie.sounds :refer [sounds]]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(def variables
  [[:smash {:at :u16                       ; what's just in front of him
            :x :u16 :y :u8                 ; where the last one was, and its pieces are
            :timer :u8                     ; while there are any
            :column :u8}]
   [:mend [:array 2 :u8] {:doc "Columns to draw again, plus 1, or 0. (Two mushrooms could smash one each)"}]])

(def ^:private cracked (screen/metatile-number roofs/metatiles (forest/legend \$)))
(def ^:private nothing (screen/metatile-number roofs/metatiles :nothing))

(def ^:private pieces-frames 24)

(def tables
  "How far the pieces have risen, by how many frames they have left (0 is the last)."
  {:smash-rise (vec (reverse (for [t (range pieces-frames)]
                               (bit-and 0xFF (Math/round (double (- (* 3 t) (* 0.16 t t))))))))})

(defn start
  "Inside draw-screen: draw this level, with all its bricks. (It's the forest or the rooftops, which are as wide as each
  other: so they're at the same places in the RAM, and everything here does for both.)"
  [name level]
  [mmc3/turn-on-ram
   (rt/banked-level name level mmc3/ram)
   (gen/move :smash/timer [:imm 0])
   (gen/fill :mend 2 [:imm 0])])

(def smash
  (sub/sub
   :smash-bricks
   "If the mushroom in :player is rolling into a cracked brick, it breaks, and so does one on top of it."
   (let [in-front (fn [dy & body]
                    (rt/when-block forest/level cracked [(gen/wide :smash/at) 0 (gen/whole :player/y) dy]
                      (rt/change-block forest/level nothing :empty)
                      body))]
     [[:lda :scroll/on]                    ; (there are none on the other maps, which are in the RAM now)
      (gen/when-flag :zero [:rts])
      [:lda :player/rolling] [:cmp [:imm 1]]
      (gen/when-flag :equal
        (gen/move16 :smash/at (gen/whole16 :player/x))
        [:lda :player/facing]
        (gen/when-flag :zero (gen/add16 :smash/at [:imm 15]))
        (in-front 8
          [:clc] [:adc [:imm 1]]           ; (A is its column)
          [:ldx :mend]
          (gen/if-flag :zero
            [:sta :mend]
            [:sta [:+ :mend 1]])
          [:lda :smash/at] [:and [:imm 0xF0]] [:sta :smash/x]
          (gen/move [:+ :smash/x 1] [:+ :smash/at 1])
          [:lda (gen/whole :player/y)] [:clc] [:adc [:imm 8]] [:and [:imm 0xF0]] [:sta :smash/y]
          (gen/move :smash/timer [:imm pieces-frames])
          (sound/play (:smash sounds))
          (in-front -8)))])))

(def mend
  (sub/sub
   :mend-bricks
   "Draw a column that's had a brick smashed. For after the camera's moved."
   (for [column [:mend [:+ :mend 1]]]
     [[:lda column]
      (gen/when-flag :not-zero
        [:sec] [:sbc [:imm 1]] [:sta :smash/column]
        (rt/redraw-column :smash/column
          (gen/move column [:imm 0]))
        [:rts])])))

(def draw
  (sub/sub
   :draw-pieces
   "The pieces of the last brick smashed fly apart, and fall."
   [[:lda :smash/timer]
    (gen/when-flag :not-zero
      [:dec :smash/timer]
      (rt/on-screen (gen/wide :smash/x)
        [:ldx :rt/oam-next]
        [:ldy :smash/timer]
        (for [[i [dx dy]] (map-indexed vector [[0 0] [8 0] [0 8] [8 8]])
              :let [at (fn [field] [:+ :oam (+ (* 4 i) field)])]]
          [[:lda :smash/y] [:clc] [:adc [:imm dy]] [:sec] [:sbc :smash-rise :y] [:sta (at 0) :x]
           [:lda [:imm pictures/chip]] [:sta (at 1) :x]
           [:lda [:imm 2]] [:sta (at 2) :x]
           (if (zero? dx)
             [[:lda :rt/sx] [:clc] [:adc :smash/timer] [:sec] [:sbc [:imm pieces-frames]]]
             [[:lda :rt/sx] [:clc] [:adc [:imm (+ dx pieces-frames)]] [:sec] [:sbc :smash/timer]])
           [:sta (at 3) :x]])
        [:txa] [:clc] [:adc [:imm 16]] [:sta :rt/oam-next]))]))
