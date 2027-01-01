(ns cartridj.tall
  "Levels taller than the screen, that scroll up and down.

  A tall level is 16 blocks wide (the screen's width) and 30 to 240 high. Heights are the
  trouble: a level 60 blocks high is 960 pixels, and a byte counts to 255. So here
  everything's height stays one byte, counted from the top of a *window* onto the
  level, 16 blocks high, and the window moves, a whole block at a time. When it goes up
  a block, everything in it is 16 pixels further down: the game adds 16 to its heights
  (`follow`'s :up), and nothing else has to know. Blocks are still lined up with heights that are
  multiples of 16, so cartridj.platformer and the runtime's `probe` work as ever.

  The picture starts :tall/fine pixels (0 to 15) below the window's top. So:

    where it is on the screen   its height - :tall/fine
    its row on the level        :tall/top + its height / 16

  What's further away than the window needs more than a byte: keep a second one, as for a wide
  level's x, and leave alone whatever's isn't 0.

  The PPU's two screens of background have to be one above the other for this
  ('horizontal mirroring'), which makes 30 rows of blocks; as the window moves, the
  row that comes into reach is drawn over the one furthest away, 7 rows off the screen.

  Make one with `level`, and name it in cartridj.runtime/program's :tall-levels. With `start`
  inside draw-screen, and then `follow` every frame. A game with :levels too needs a chip that can
  change the mirroring: see `start`.

  A level takes 40 bytes for each of its rows. With a :bank (any name), it's kept in that bank of the cartridge
  instead of with the program, and copied to the cartridge's RAM when it starts: see cartridj.runtime/banked-tall-level."
  (:require [cartridj.screen :as screen]
            [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(def ^:private ring "Rows of blocks that the PPU has room for." 30)
(def ^:private ahead "How many rows above the window are drawn." 7)

;; ---------------------------------------------------------------------------
;; The level, as data

(defn level
  "A level drawn as text: 30 to 240 rows of 16. `:metatiles` and `:legend` as for
  cartridj.screen/screen. Returns {:height, :ids (row by row), :kinds (a column at a time, with one
  more that's solid at the bottom of each), :palettes (8 bytes a row, 2 blocks in each)}."
  [{:keys [metatiles legend] drawn :rows}]
  (let [height (count drawn)]
    (when-not (and (<= ring height 240) (every? #(= 16 (count %)) drawn))
      (throw (ex-info (str "A tall level is 30 to 240 rows of 16 characters. This has " height " rows of "
                           (vec (distinct (map count drawn))))
                      {:rows drawn})))
    (let [grid (mapv (fn [row]
                       (mapv (fn [ch]
                               (let [k (or (get legend ch)
                                           (throw (ex-info (str "The character " (pr-str ch) " isn't in the :legend") {:char ch})))]
                                 (when-not (contains? metatiles k)
                                   (throw (ex-info (str "The :legend says " (pr-str ch) " is " k ", which isn't one of the :metatiles") {:metatile k})))
                                 k))
                             row))
                     drawn)
          kind (fn [k] (let [m (metatiles k)] (screen/kinds (or (:kind m) (if (:solid? m) :solid :empty)))))
          palette (fn [k] (:palette (metatiles k) 0))]
      {:height height
       :base 0
       :ids (vec (for [row grid, k row] (screen/metatile-number metatiles k)))
       :kinds (vec (for [c (range 16), r (range (inc height))]
                     (if (= r height) 1 (kind (get-in grid [r c])))))
       :palettes (vec (for [row grid, [a b] (partition 2 row)]
                        (bit-or (palette a) (bit-shift-left (palette b) 2))))})))

(defn stack
  "For a game with several tall levels: the same ones, each with its place among the others
  (:base) worked out. They share one table, of 256 rows, where each takes a row more than its height."
  [& levels]
  (let [bases (reductions + 0 (map (comp inc :height) levels))]
    (when (> (last bases) 256)
      (throw (ex-info (str "The tall levels have " (- (last bases) (count levels)) " rows between them; there's room for "
                           (- 256 (count levels)))
                      {:heights (map :height levels)})))
    (mapv #(assoc %1 :base %2) levels bases)))

(def variables
  [[:tall {:on :bool
           :top :u8                        ; the window's top: a row of the level
           :base :u8                      ; how far down the table its rows start
           :fine :u8                       ; how far down it the picture starts
           :scroll :u8 :side :u8           ; the same, as the PPU wants it
           :by :u8
           :row :u8 :at :u8                ; being drawn: a row of the level, and of its screen
           :low :u8
           :pending :bool
           :ppu :u16 :attr :u16}]
   [:tall-kinds [:array 256 :u8] {:hide true}]     ; what's in the window, as `solid-at` wants it
   [:tall-tiles [:array 64 :u8] {:hide true}]
   [:tall-attrs [:array 128 :u8] {:hide true}]])   ; a copy of the PPU's palette bytes

(defn- column-label "Where a column's kinds are." [c] (keyword "tall-column" (str c)))

(defn code
  "The tables in the ROM, for cartridj.runtime/program: the levels one after another, a row apart."
  [levels]
  (let [levels (sort-by :base (vals levels))]
    (when-not (= (map :base levels) (butlast (reductions + 0 (map (comp inc :height) levels))))
      (throw (ex-info "With more than one of the :tall-levels, make them with cartridj.tall/stack, and name all it returns"
                      {:bases (map :base levels)})))
    [[:label :tall-level/ids] (for [{:keys [ids]} levels] [[:db ids] [:db (repeat 16 0)]])
     (for [c (range 16)]
       [[:label (column-label c)]
        (for [{:keys [height kinds]} levels] [:db (nth (partition (inc height) kinds) c)])])
     [:label :tall-level/palettes] (for [{:keys [palettes]} levels] [[:db palettes] [:db (repeat 8 0)]])]))

;; In a bank, each level has the same shape as that table, as if it were the only one: so the code that
;; reads them only has to have the labels' addresses in RAM instead.

(def ^:private ram "Where the levels from banks are copied to: the start of the cartridge's RAM, on any chip." 0x6000)

(defn table-rows
  "For the :tall-levels that are in banks: how many rows the table in RAM has, a row more than the highest of them."
  [levels]
  (when-not (every? :bank (vals levels))
    (throw (ex-info "If one of the :tall-levels has a :bank, they all need one" {:without (keys (remove (comp :bank val) levels))})))
  (when-not (every? (comp zero? :base) (vals levels))
    (throw (ex-info "Tall levels with a :bank have a table each, so they aren't to be made with cartridj.tall/stack" {})))
  (let [rows (inc (apply max (map :height (vals levels))))]
    (when (> (* 40 rows) 8192)
      (throw (ex-info (str "A tall level of " (dec rows) " rows is too high to keep in 8 KB of RAM: 203 at most") {:height (dec rows)})))
    rows))

(defn banked-bytes
  "What's in the bank for a level: the table, `rows` high, with only this level in it."
  [rows {:keys [height ids kinds palettes]}]
  (let [fill (fn [n value bytes] (take n (concat bytes (repeat value))))]
    (vec (concat (fill (* 16 rows) 0 ids)
                 (mapcat #(fill rows 1 %) (partition (inc height) kinds))
                 (fill (* 8 rows) 0 palettes)))))

(defn ram-symbols "Where the parts of that table are in RAM, and how many times 256 bytes it is." [rows]
  (into {:tall-level/ram ram
         :tall-level/pages (quot (+ (* 40 rows) 255) 256)
         :tall-level/ids ram
         :tall-level/palettes (+ ram (* 32 rows))}
        (for [c (range 16)] [(column-label c) (+ ram (* rows (+ 16 c)))])))

;; ---------------------------------------------------------------------------
;; Drawing a row

(defn- times-16 "A * 16 + the address `table`, into the pointer `to`. Uses X." [table to]
  [[:tax] [:lsr :a] [:lsr :a] [:lsr :a] [:lsr :a] [:sta [:+ to 1]]
   [:txa] [:asl :a] [:asl :a] [:asl :a] [:asl :a]
   [:clc] [:adc [:imm [:lo table]]] [:sta to]
   [:lda [:+ to 1]] [:adc [:imm [:hi table]]] [:sta [:+ to 1]]])

(def ^:private in-ring
  (sub/sub
   :tall-in-ring
   "Where row A of the level goes in the PPU: X is 0 for the upper screen or 2 for the lower, and A the
  row of blocks there, 0 to 14."
   (let [again (asm/genlabel "ring") done (asm/genlabel "ringed")]
     [[:ldx [:imm 0]]
      [:label again]
      [:cmp [:imm ring]] [:bcc done]
      [:sbc [:imm ring]] [:jmp again]
      [:label done]
      [:cmp [:imm 15]]
      (gen/when-flag :carry [:sbc [:imm 15]] [:ldx [:imm 2]])])))

(def prepare-row
  (sub/sub
   :tall-prepare-row
   "Work out row :tall/row, for the NMI to draw (or `flush-row`, if the picture's off): its tiles, its palette bytes, and where they go. Uses A, X and Y."
   [[:lda :tall/row] [:clc] [:adc :tall/base]
    (times-16 :tall-level/ids :rt/pointer)
    (for [c (range 16)]
      [[:ldy [:imm c]] [:lda [:ind :rt/pointer] :y] [:tax]
       (for [[table at] [[:metatiles/tl 0] [:metatiles/tr 1] [:metatiles/bl 32] [:metatiles/br 33]]]
         [[:lda table :x] [:sta [:+ :tall-tiles (+ at (* 2 c))]]])])
    [:lda :tall/row]
    (call in-ring)
    [:sta :tall/at]
    ;; the tiles: $2000 or $2800, and 64 for each row
    [:lsr :a] [:lsr :a]
    [:sta [:+ :tall/ppu 1]]
    [:txa] [:asl :a] [:asl :a] [:ora [:imm 0x20]] [:ora [:+ :tall/ppu 1]] [:sta [:+ :tall/ppu 1]]
    [:lda :tall/at] (repeat 6 [:asl :a]) [:sta :tall/ppu]
    ;; the palette bytes: $23C0 or $2BC0, and 8 for each two rows
    [:txa] [:asl :a] [:asl :a] [:ora [:imm 0x23]] [:sta [:+ :tall/attr 1]]
    [:lda :tall/at] [:lsr :a] [:asl :a] [:asl :a] [:asl :a] [:sta :rt/temp]
    [:ora [:imm 0xC0]] [:sta :tall/attr]
    ;; they're shared with the row above or below, so its half is kept
    [:txa] (repeat 5 [:asl :a]) [:ora :rt/temp] [:tax]
    [:lda :tall/row] [:clc] [:adc :tall/base] [:tay]
    (repeat 5 [:lsr :a]) [:sta [:+ :rt/pointer 1]]
    [:tya] (repeat 3 [:asl :a])
    [:clc] [:adc [:imm [:lo :tall-level/palettes]]] [:sta :rt/pointer]
    [:lda [:+ :rt/pointer 1]] [:adc [:imm [:hi :tall-level/palettes]]] [:sta [:+ :rt/pointer 1]]
    [:stx :tall/low]
    [:ldy [:imm 0]]
    (gen/do-while :not-equal
      [:lda :tall/at] [:lsr :a]
      (gen/if-flag :no-carry
        [[:lda :tall-attrs :x] [:and [:imm 0xF0]] [:ora [:ind :rt/pointer] :y]]
        [[:lda :tall-attrs :x] [:and [:imm 0x0F]] [:sta :rt/temp]
         [:lda [:ind :rt/pointer] :y] (repeat 4 [:asl :a]) [:ora :rt/temp]])
      [:sta :tall-attrs :x]
      [:inx] [:iny] [:cpy [:imm 8]])
    (gen/move :tall/pending [:imm 1])]))

(def flush-row
  (sub/sub
   :tall-flush-row
   "Copy the prepared row into the PPU: in vertical blank, or with the picture off. Uses A and X."
   [[:bit :ppustatus]
    [:lda [:+ :tall/ppu 1]] [:sta :ppuaddr] [:lda :tall/ppu] [:sta :ppuaddr]
    [:ldx [:imm 0]]
    (gen/do-while :not-equal
      [:lda :tall-tiles :x] [:sta :ppudata] [:inx] [:cpx [:imm 64]])
    [:lda [:+ :tall/attr 1]] [:sta :ppuaddr] [:lda :tall/attr] [:sta :ppuaddr]
    [:ldx :tall/low]
    (for [i (range 8)] [[:lda [:+ :tall-attrs i] :x] [:sta :ppudata]])
    (gen/move :tall/pending [:imm 0])]))

(def show
  "For the runtime's NMI handler: the picture's place, if a tall level is showing."
  [[:lda :rt/ctrl] [:ora :tall/side] [:sta :ppuctrl]
   [:lda [:imm 0]] [:sta :ppuscroll]
   [:lda :tall/scroll] [:sta :ppuscroll]])

;; ---------------------------------------------------------------------------
;; The window

(def ^:private look-in
  (sub/sub
   :tall-look-in
   "Copy the kinds of block in the window to where `solid-at` looks. Uses A, X and Y."
   [[:lda :tall/top] [:clc] [:adc :tall/base] [:tax]
    [:ldy [:imm 0]]
    (gen/do-while :not-equal
      (for [c (range 16)]
        [[:lda (column-label c) :x] [:sta [:+ :tall-kinds (* 16 c)] :y]])
      [:inx] [:iny] [:cpy [:imm 16]])]))

(def ^:private place
  (sub/sub
   :tall-place
   "Work out the scroll, from the window's top and how far down it the picture starts. Uses A and X."
   [[:lda :tall/top]
    (call in-ring)
    [:stx :tall/side]
    (repeat 4 [:asl :a]) [:ora :tall/fine] [:sta :tall/scroll]]))

(defn start
  "Inside `draw-screen`: show `a-level` from now on, with its row `top` (an operand) at the top
  of the picture (height - 15 at most). `mirror` is code to have the PPU's screens one above the
  other: (cartridj.mmc3/mirror :horizontal), or nothing, if the cartridge has no :levels. Uses A, X and Y."
  [{:keys [height base]} top & mirror]
  (let [again (asm/genlabel "draw-row")]
    [mirror
     (gen/move :tall/top top)
     (gen/move :tall/base [:imm base])
     (gen/move :tall/fine [:imm 0])
     (gen/move16 :camera/x [:imm 0])
     (gen/move :scroll/on [:imm 0])
     (gen/move16 :rt/map [:imm :tall-kinds])
     (call look-in)
     (call place)
     ;; the 30 rows round it
     [:lda :tall/top] [:sec] [:sbc [:imm ahead]]
     (gen/when-flag :no-carry [:lda [:imm 0]])
     [:cmp [:imm (- height ring)]]
     (gen/when-flag :carry [:lda [:imm (- height ring)]])
     [:sta :tall/row]
     (gen/move :tall/by [:imm ring])
     [:label again]
     (call prepare-row)
     (call flush-row)
     [:inc :tall/row]
     [:dec :tall/by]
     [:bne again]
     (gen/move :tall/on [:imm 1])]))

(defn stop
  "Inside `draw-screen`, for other screens: no tall level from now on. `mirror` as for `start`, to put the
  PPU's screens back as the game's :levels need them. Uses A."
  [& mirror]
  [mirror
   [:lda [:imm 0]]
   [:sta :tall/on] [:sta :tall/fine] [:sta :tall/pending]])

(defn follow
  "Move the picture to keep up with something whose height is `y` (one byte, in the window). It
  can be anywhere from `above` to `below` pixels down the screen before the picture moves, and then that moves
  `most` pixels a frame at most (15 or less). It stops at the level's ends.

  When the window moves, the code `up` or `down` runs: it has to add 16 to every height the game
  keeps, or take 16 off. Once an :update, after everything's moved and before it's drawn. Uses A, X and Y."
  [{:keys [height]} y {:keys [above below most up down]}]
  (let [done (asm/genlabel "followed")
        far (asm/genlabel "down")
        by (fn [] [[:cmp [:imm most]] (gen/when-flag :carry [:lda [:imm most]]) [:sta :tall/by]])
        draw (fn [] [(call look-in) (call prepare-row)])
        skip (fn [] (call look-in))]
    [(gen/with-operand :lda y) [:sec] [:sbc :tall/fine]
     (gen/when-flag :no-carry [:lda [:imm 0]])
     [:cmp [:imm above]]
     (gen/when-flag :no-carry
       [:eor [:imm 0xFF]] [:sec] [:adc [:imm above]]                ; above - it
       (by)
       [:lda :tall/fine] [:sec] [:sbc :tall/by] [:sta :tall/fine]
       (gen/when-flag :no-carry
         [:lda :tall/top]
         (gen/if-flag :zero
           (gen/move :tall/fine [:imm 0])
           [[:lda :tall/fine] [:clc] [:adc [:imm 16]] [:sta :tall/fine]
            [:dec :tall/top]
            [:lda :tall/top] [:sec] [:sbc [:imm ahead]] [:sta :tall/row]
            (gen/if-flag :carry (draw) (skip))
            up]))
       (call place)
       [:jmp done])
     [:cmp [:imm (inc below)]]
     (gen/when-flag :carry
       [:sec] [:sbc [:imm below]]
       (by)
       [:lda :tall/top] [:cmp [:imm (- height 15)]]
       (gen/when-flag :carry [:jmp done])                             ; at the bottom
       [:lda :tall/fine] [:clc] [:adc :tall/by] [:sta :tall/fine]
       [:cmp [:imm 16]]
       (gen/when-flag :carry
         [:sbc [:imm 16]] [:sta :tall/fine]
         [:inc :tall/top]
         [:lda :tall/top] [:cmp [:imm (- height 15)]]
         (gen/when-flag :carry (gen/move :tall/fine [:imm 0]))
         [:lda :tall/top] [:clc] [:adc [:imm (- ring ahead 1)]] [:sta :tall/row]
         [:cmp [:imm height]]
         (gen/if-flag :no-carry (draw) (skip))
         down)
       (call place))
     [:label done]]))
