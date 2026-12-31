(ns poco.blocks
  "The screens as blocks, not tiles.

  A screen's 1024 bytes of background (960 tiles and 64 attribute bytes) don't
  pack well: every block is four different tiles, so there are hardly any
  runs (cartridj.screen/pack: about 2000 bytes a screen). But a screen is only
  16 by 15 *blocks*, and there are few kinds of block. So the cartridge
  keeps, for each screen, one byte a block (which kind of block it is: 240
  bytes), and the 64 attribute bytes; and for each area of the world four tables
  (the tile in each corner of each kind of block). `draw-blocks` writes the four tiles
  of every block to video memory.

  The blocks' numbers are their places in their area's list (poco.world/areas): the screens of an
  area use the same ones. The areas' tables are in banks of their own, so
  another area takes nothing from the 32 KB that's always there but 4 bytes (`tables`)."
  (:require [cartridj.mmc1 :as mmc1]
            [cartridj.screen :as screen]
            [poco.art :as art]
            [poco.world :as world]
            [zeropage.asm :as asm]
            [zeropage.sub :as sub]))

(def ^:private corners
  "The order of an area's four tables, of 256 bytes each." [:tl :tr :bl :br])

(defn corner-bytes
  "An area's four tables, one after another: the tile at each corner of each of its `blocks`, by
  block number, each filled out to 256 bytes (so that they're a fixed distance apart)."
  [{:keys [blocks tiles]}]
  (let [drawn (mapv (art/block-in tiles) blocks)]
    (vec (mapcat (fn [corner] (take 256 (concat (map #(nth % corner) drawn) (repeat 0))))
                 (range (count corners))))))

(defn- label [area] (keyword "area" (name area)))

(def ^:private banks
  "The areas by the bank that keeps their tables: [[:areas-1 [[area details] ...]] ...]."
  (vec (map-indexed (fn [i areas] [(keyword (str "areas-" (inc i))) (vec areas)])
                    (partition-all (quot 16384 (* 256 (count corners))) world/areas))))

(def bank-tables
  "What's in the banks (see cartridj.runtime/program): each area's `corner-bytes`."
  (into (array-map)
        (for [[bank areas] banks]
          [bank (into (array-map) (for [[area details] areas] [(label area) (corner-bytes details)]))])))

(def tables
  "The tables that are always there, by area number: which set of tiles it's drawn from, and where
  its corners are (the bank, and the address in it)."
  (let [each (for [[bank areas] banks, [area _] areas] [bank area])]
    {:area-tiles (mapv (fn [[_ area]] [:lo (keyword "tiles" (name area))]) each)
     :area-bank  (mapv (fn [[bank _]] [:lo (keyword "bank" (name bank))]) each)
     :area-lo    (mapv (fn [[_ area]] [:lo (label area)]) each)
     :area-hi    (mapv (fn [[_ area]] [:hi (label area)]) each)}))

(def blocks-size "Bytes of a screen's blocks: 16 by 15." 240)
(def attributes-size "Bytes of a screen's attributes." 64)
(def solid-size "Bytes of what's solid in a screen." 256)

(defn screen-bytes
  "What the cartridge keeps of a screen's picture. `details` are the screen's in poco.world/screens, and
  `screen` is what cartridj.screen/screen made of it: its blocks (240
  bytes), then its attributes (64), then what's solid (256, as the runtime looks it up)."
  [{:keys [rows] :as details} screen]
  (let [number (zipmap (:blocks (get (into {} world/areas) (world/area-of details))) (range))]
    (vec (concat (for [row rows, ch row] (number (world/legend ch)))
                 (:attributes screen)
                 (screen/kind-columns (:solid screen))))))

(defn draw-blocks
  "Code for a routine, to go in the last bank (see cartridj.runtime/program's :fixed), as it reads the
  area's tables where they are, in another bank. Call it with JSR :draw-blocks, X the number of the
  area, inside `draw-screen` (the NMI is off): it writes the 15 rows of
  blocks at `from` (16 block numbers a row) as tiles to video memory, from wherever PPUADDR
  points: the row's top halves (two tiles a block), then its bottom halves, and so on down.
  (See `draw-attributes` for what comes after.) A, X and Y are changed, and
  :rt/pointer and :rt/cursor."
  [from]
  (let [;; :rt/pointer is at the tiles for the left of each block, and :rt/cursor for the right
        half (fn [label]
               [[:ldx :rt/temp]
                [:lda [:imm 16]] [:sta :rt/temp2]
                [:label label]
                [:ldy from :x]
                [:lda [:ind :rt/pointer] :y] [:sta :ppudata]
                [:lda [:ind :rt/cursor] :y] [:sta :ppudata]
                [:inx]
                [:dec :rt/temp2]
                [:bne label]])
        tables (fn [move] (for [high [[:+ :rt/pointer 1] [:+ :rt/cursor 1]], _ (range 2)] [move high]))]
    [[:label :draw-blocks]
     [:lda :area-lo :x] [:sta :rt/pointer] [:sta :rt/cursor]
     [:lda :area-hi :x] [:sta [:+ :rt/pointer 1]]
     [:clc] [:adc [:imm 1]] [:sta [:+ :rt/cursor 1]]
     [:lda :area-bank :x]                ; (the tables above can be in bank 0: they're gone from here)
     mmc1/switch-bank
     [:lda [:imm 0]] [:sta :rt/temp]
     [:label :draw-blocks-row]
     (half :draw-blocks-top)
     (tables :inc)                       ; on to the bottom corners' tables, two further on
     (half :draw-blocks-bottom)
     (tables :dec)
     [:lda :rt/temp] [:clc] [:adc [:imm 16]] [:sta :rt/temp]
     [:cmp [:imm blocks-size]]
     [:bne :draw-blocks-row]
     [:lda [:imm 0]]
     mmc1/switch-bank
     [:rts]]))

(def draw-attributes
  (sub/sub
   :draw-attributes
   "Write the 64 bytes that :rt/pointer points at to video memory (the
  attribute table, after the tiles)."
   (let [more (asm/genlabel "attribute")]
     [[:ldy [:imm 0]]
      [:label more]
      [:lda [:ind :rt/pointer] :y] [:sta :ppudata]
      [:iny]
      [:cpy [:imm 64]]
      [:bne more]])))
