(ns shroomie.title
  "The title picture, and what moves on it.

  It's painted in resources/assets/detailed (build-title.lua), and made into tiles by
  shroomie.import. It takes nearly all of a bank of 256 tiles, and has colors of its own, so
  the title switches both in (`show`), and the other screens switch the game's back
  (`show-game`)."
  (:require [cartridj.chr :as chr]
            [cartridj.font :as font]
            [cartridj.mmc3 :as mmc3]
            [cartridj.runtime :as rt]
            [cartridj.screen :as screen]
            [cartridj.tall :as tall]
            [shroomie.pictures :as pictures]
            [shroomie.raccoon :as raccoon]
            [shroomie.boss :as boss]
            [shroomie.title-art :as picture]
            [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

;; ---------------------------------------------------------------------------
;; The picture, with the menu's words on it

(def ^:private words "Column, row (in tiles) and what it says." [[18 11 "1 PLAYER"] [18 13 "2 PLAYERS"]])

(def ^:private letters (vec (sort (disj (set (mapcat last words)) \space))))

(def tiles
  "The picture's, and then the letters', in the palettes' last color: the night's is white."
  (into (mapv chr/tile picture/tiles)
        (for [letter letters
              :let [tile (nth font/tiles (font/tile-of letter))
                    drawn (map bit-or (take 8 tile) (drop 8 tile))]]
          (vec (concat drawn drawn)))))

(when (> (count tiles) 256)
  (throw (ex-info (str "The title has " (count tiles) " tiles, and there's room for 256") {})))

(def ^:private night-palette 3)

(def screen
  (let [written (for [[col row text] words, [i ch] (map-indexed vector text) :when (not= ch \space)]
                  [(+ col i) row (+ (count picture/tiles) (.indexOf #?(:clj ^java.util.List letters :cljs (to-array letters)) ch))])]
    (screen/from-tiles
     {:grid (reduce (fn [grid [col row tile]] (assoc grid (+ (* 32 row) col) tile)) picture/grid written)
      :block-palettes (reduce (fn [ps [col row _]] (assoc ps (+ (* 16 (quot row 2)) (quot col 2)) night-palette))
                              picture/block-palettes written)
      :solid (vec (repeat 15 "................"))})))

(def ^:private moonlit "The raccoon's colors here: his black would be lost against the sky." [0x0C 0x10 0x30])

(def ^:private colors
  (let [sprites (subvec (vec pictures/palettes) 16 29)]
    (-> (vec (mapcat #(cons picture/backdrop %) picture/palettes))
        (into sprites)
        (into moonlit)
        (assoc 16 picture/backdrop))))           ; (the PPU has only one backdrop, and this is it too)

;; ---------------------------------------------------------------------------
;; What moves

(def ^:private gold 0x38)

(def tables
  {:title-colors colors
   ;; a step every 8 frames: the letters' lightest color, and the stars' points
   :title-gleam (vec (concat [0x30 0x30] (repeat 30 gold)))
   :title-twinkle (vec (take 32 (cycle [0x21 0x11 0x01 0x11 0x21 0x31 0x31 0x31])))
   :title-sway [0 1 3 4 6 7 8 8 8 8 7 6 4 3 1 0]
   :raccoon-fidgets (mapv raccoon/pose [:stand :stand :wind-up :throw])})

(def variables [[:title-clock :u16]])

(defn- load-colors "Inside `draw-screen`: all 32 colors, from a table." [label]
  [[:bit :ppustatus]
   [:lda [:imm 0x3F]] [:sta :ppuaddr]
   [:lda [:imm 0]] [:sta :ppuaddr]
   [:tax]
   (let [again (asm/genlabel "color")]
     [[:label again] [:lda label :x] [:sta :ppudata] [:inx] [:cpx [:imm 32]] [:bne again]])])

(def show "Inside `draw-screen`: the title's tiles and colors, from now on."
  [(tall/stop (mmc3/mirror :vertical)) (rt/show-tiles :title :mmc3) (load-colors :title-colors)])

(defn show-game "Inside `draw-screen`: the game's." []
  [(tall/stop (mmc3/mirror :vertical)) (rt/show-tiles nil :mmc3) (load-colors :palettes)])

(def put-raccoon
  "He's on the ledge at the right, facing left. (He's put back where he belongs when the game begins.)"
  [(gen/move :boss/state (boss/state :standing))
   (gen/move :boss/pose [:imm 0])
   (gen/move16 :boss/x [:imm (gen/fixed 200)])
   (gen/move :boss/y [:imm 112])
   (gen/move :boss/flip [:imm 0x40])])

(def ^:private spores "Across, and how far down they begin." [[14 20] [60 130] [112 220] [140 60] [176 170] [236 100]])

(def move
  (sub/sub
   :title-move
   "The letters gleam, the stars twinkle, spores drift up behind it all, and the raccoon fidgets."
   [(gen/inc16 :title-clock)
    [:lda :rt/frame] (repeat 3 [:lsr :a]) [:tay]
    (rt/queue 0x3F03 [[:lda :title-gleam :y]])
    (rt/queue 0x3F0E [[:lda :title-twinkle :y]])
    ;; half a pixel a frame: the clock's bits 1 to 8
    [:lda [:+ :title-clock 1]] [:lsr :a] [:lda :title-clock] [:ror :a] [:sta :rt/temp2]
    [:ldx :rt/oam-next]
    (for [[i [x y]] (map-indexed vector spores)
          :let [at (fn [field] [:+ :oam (+ (* 4 i) field)])]]
      [[:lda [:imm y]] [:sec] [:sbc :rt/temp2] [:sta (at 0) :x]
       (repeat 3 [:lsr :a]) [:and [:imm 15]] [:tay]
       [:lda :title-sway :y] [:clc] [:adc [:imm x]] [:sta (at 3) :x]
       [:lda [:imm pictures/spore]] [:sta (at 1) :x]
       [:lda [:imm 0x22]] [:sta (at 2) :x]])      ; behind the picture, in the acorns' colors
    [:txa] [:clc] [:adc [:imm (* 4 (count spores))]] [:sta :rt/oam-next]
    [:lda :rt/frame] (repeat 6 [:lsr :a]) [:tay]
    [:lda :raccoon-fidgets :y] [:sta :boss/pose]
    (call raccoon/draw)]))
