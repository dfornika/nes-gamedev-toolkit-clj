(ns shroomie.words
  "Words on a screen, kept as a table: several screens can share a picture, and have words of their own."
  (:require [cartridj.font :as font]
            [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(defn table
  "[[column row text] ...], for `write`. Each line is where it goes (the high byte first), its letters, and
  then 0xFF. And there's an 0xFF after them all."
  [lines]
  (let [bytes (vec (concat (mapcat (fn [[col row text]]
                                     (let [at (+ 0x2000 (* 32 row) col)]
                                       (concat [(quot at 256) (rem at 256)] (font/encode text) [0xFF])))
                                   lines)
                           [0xFF]))]
    (when (> (count bytes) 256)
      (throw (ex-info (str "These words take " (count bytes) " bytes, and there's room for 256") {:lines lines})))
    bytes))

(def ^:private write-words
  (let [line (asm/genlabel "line") letter (asm/genlabel "letter")]
    (sub/sub
     :write-words
     "Write the words in the table :rt/pointer has, with the picture off."
     [[:ldy [:imm 0]]
      [:label line]
      [:lda [:ind :rt/pointer] :y]
      (gen/when-flag :negative [:rts])
      [:sta :ppuaddr] [:iny]
      [:lda [:ind :rt/pointer] :y] [:sta :ppuaddr] [:iny]
      [:label letter]
      [:lda [:ind :rt/pointer] :y] [:iny]
      [:cmp [:imm 0xFF]] [:beq line]
      [:sta :ppudata]
      [:jmp letter]])))

(defn write "Inside `draw-screen`: the words in the table `label`." [label]
  [(gen/move16 :rt/pointer [:imm label])
   (call write-words)])
