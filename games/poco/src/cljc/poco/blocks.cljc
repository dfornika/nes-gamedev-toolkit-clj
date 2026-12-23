(ns poco.blocks
  "The screens as blocks, not tiles.

  A screen's 1024 bytes of background (960 tiles and 64 attribute bytes) don't
  pack well: every block is four different tiles, so there are hardly any
  runs (cartridj.screen/pack: about 2000 bytes a screen). But a screen is only
  16 by 15 *blocks*, and there are few kinds of block. So the cartridge
  keeps, for each screen, one byte a block (which kind of block it is: 240
  bytes), and the 64 attribute bytes; and one set of four tables (the tile
  in each corner of each kind of block). `draw-blocks` writes the four tiles
  of every block to video memory.

  The blocks' numbers are their places in `numbering`: every screen uses the
  same ones."
  (:require [cartridj.screen :as screen]
            [poco.art :as art]
            [poco.world :as world]
            [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub]))

(def numbering
  "The names of the blocks that the world's screens use, in order: a block's number is its place."
  (let [used (into (sorted-set) (for [[_ {:keys [rows]}] world/screens, row rows, ch row] (world/legend ch)))]
    (when (> (count used) 256)
      (throw (ex-info (str "The screens use " (count used) " different blocks, and a block's number is a byte: 256 at most") {})))
    (vec used)))

(def corner-tables
  "The tables of the tile at each corner of each block, by block number: {:block/tl [...] ...}."
  (let [{:keys [tl tr bl br]} (screen/metatile-tables (select-keys art/metatiles numbering))]
    {:block/tl tl :block/tr tr :block/bl bl :block/br br}))

(def blocks-size "Bytes of a screen's blocks: 16 by 15." 240)
(def attributes-size "Bytes of a screen's attributes." 64)
(def solid-size "Bytes of what's solid in a screen." 256)

(defn screen-bytes
  "What the cartridge keeps of a screen's picture, with its :rows (as in poco.world), its
  `legend` and its `screen` (what cartridj.screen/screen made of it): its blocks (240
  bytes), then its attributes (64), then what's solid (256, as the runtime looks it up)."
  [legend rows screen]
  (let [number (zipmap numbering (range))]
    (vec (concat (for [row rows, ch row] (number (legend ch)))
                 (:attributes screen)
                 (screen/kind-columns (:solid screen))))))

(def draw-blocks
  (sub/sub
   :draw-blocks
   "Write the 15 rows of blocks that :rt/pointer points at (16 block numbers
  a row) as tiles to video memory, from wherever PPUADDR points: the row's
  top halves (two tiles a block), then its bottom halves, and so on down.
  (See `draw-attributes` for what comes after.)"
   (let [row (asm/genlabel "blockrow")
         top (asm/genlabel "tophalf")
         bottom (asm/genlabel "bottomhalf")
         half (fn [label left right]
                [[:ldy :rt/temp]
                 [:lda [:imm 16]] [:sta :rt/temp2]
                 [:label label]
                 [:lda [:ind :rt/pointer] :y] [:tax]
                 [:lda left :x] [:sta :ppudata]
                 [:lda right :x] [:sta :ppudata]
                 [:iny]
                 [:dec :rt/temp2]
                 [:bne label]])]
     [[:lda [:imm 0]] [:sta :rt/temp]
      [:label row]
      (half top :block/tl :block/tr)
      (half bottom :block/bl :block/br)
      [:lda :rt/temp] [:clc] [:adc [:imm 16]] [:sta :rt/temp]
      [:cmp [:imm 240]]
      [:bne row]])))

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
