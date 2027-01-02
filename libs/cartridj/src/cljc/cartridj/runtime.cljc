(ns cartridj.runtime
  "The part of an NES game that's the same in every game, so a game only
  has to say what's different about it.

  A game is described as a *finite state machine*: a set of states (title
  screen, playing, game over...), of which it's in exactly one at a time,
  and transitions between them. Each state has actions, which are code:

    :enter   the entry action: run once, on arriving in the state
    :update  run every frame while in the state
    :exit    the exit action: run once, on leaving it

  (all optional), and the code asks for a transition with
  (transition :playing).

    (program
     {:name \"mygame.nes\"
      :variables [[:score :u8] ...]          ; as for cartridj.memory
      :tiles     [...]                       ; the graphics
      :palettes  [...]                       ; 32 colors
      :initial   :title                      ; the initial state
      :states    [[:title   {:enter [...] :update [...]}]
                  [:playing {:enter [...] :update [...] :exit [...]}]]})

  `program` wraps that in everything else an NES program needs and
  returns a built cartridge (as cartridj.rom/nrom does).

  What the runtime does each frame:

    main loop                          NMI (at every vertical blank)
    ---------                          ---
    read the controller                if the main loop finished its frame:
    if a transition was asked for,       copy the sprites to the PPU
      run :exit, then the new :enter     write queued changes to the background
    run the state's :update
    hide the sprites not drawn         set scroll, turn the picture on
    say 'frame finished', and wait     count the frame

  The split matters because the PPU's memory can only be written while
  it isn't drawing: during vertical blank, which lasts about 2,270 CPU
  cycles. So game code never writes to the PPU. It draws sprites into a
  copy in ordinary memory (`sprite`, `metasprite`), and asks for
  background changes by adding them to a queue (`queue`); the NMI handler
  passes both on at the right moment.

  The exception is drawing a whole screen, which is far too much for one
  vertical blank. `draw-screen` turns the picture off while it does that
  (the screen goes blank for a moment, as it does in real games between
  screens).

  What a game's code can use:

    :pad/held :pad/pressed    the controller: buttons down now, and ones
                              that went down this frame (see `when-held`)
    :rt/frame                 counts frames
    :rt/state :rt/next        the current state, and the one asked for
    (transition :playing)     ask for a transition to another state
    (call random)             a random byte in A
    (sprite ...) (metasprite ...) (queue ...) (draw-screen ...)
    (when-room 4 ...)         draw those 4 sprites only if there's room for them
    (background :title)       inside draw-screen: a whole screen from :screens
    (probe x dx y dy)         what kind of block is there? (see `solid-at`)
    (on-kinds [:solid] ...)   ...and if it's one of these, do something
    (play-song :theme)        music, from :songs; (stop-music)

  More of an engine is built on this: cartridj.objects (a pool of
  things that come and go), cartridj.platformer (gravity, jumping,
  standing on things) and cartridj.sound (sound effects)."
  (:require [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]
            [cartridj.chr :as chr]
            [cartridj.font :as font]
            [cartridj.hardware :as hw]
            [cartridj.memory :as memory]
            [cartridj.rom :as rom]
            [cartridj.mmc1 :as mmc1]
            [cartridj.mmc3 :as mmc3]
            [cartridj.music :as music]
            [cartridj.screen :as screen]
            [cartridj.sound :as sound]
            [cartridj.tall :as tall]))

;; ---------------------------------------------------------------------------
;; The controller

(def read-pad
  (sub/sub
   :read-pad
   "Read controller 1 into :pad/held, and work out :pad/pressed (the
  buttons that weren't down last frame).

  Writing 1 then 0 to JOY1 makes the controller take a snapshot of its
  buttons. Each read of JOY1 then gives the next one in bit 0: A, B,
  Select, Start, Up, Down, Left, Right. LSR moves that bit into the carry
  flag, and ROL moves the carry into :pad/held from the right. The 1 that
  :pad/held starts with falls out of the left after 8 ROLs, into the
  carry, and stops the loop."
   [(gen/move :pad/previous :pad/held)
    [:lda [:imm 1]]
    [:sta :joy1]
    [:sta :pad/held]
    [:lsr :a]
    [:sta :joy1]
    (gen/do-while :no-carry
                  [:lda :joy1]
                  [:lsr :a]
                  [:rol :pad/held])
    [:lda :pad/previous]
    [:eor [:imm 0xFF]]
    [:and :pad/held]
    [:sta :pad/pressed]]))

;; A second controller, for a game with :controllers 2 (see `program`).

(def ^:private read-pad-2
  (sub/sub
   :read-pad-2
   "Read controller 2 into :pad2/held and :pad2/pressed. It took its
  snapshot when `read-pad` told controller 1 to: they share the wire."
   [[:lda :pad2/held] [:pha]
    (gen/move :pad2/held [:imm 1])
    (gen/do-while :no-carry
                  [:lda :joy2]
                  [:lsr :a]
                  [:rol :pad2/held])
    [:pla]
    [:eor [:imm 0xFF]]
    [:and :pad2/held]
    [:sta :pad2/pressed]]))

(defn swap-controllers
  "Make controller 2 the one that :pad/held, `when-held` and the rest are about, and 1
  the other. Do it again to change back, before the frame ends: so the same
  code can move both players. For a game with :controllers 2. Uses A and X."
  []
  (for [[a b] [[:pad/held :pad2/held] [:pad/pressed :pad2/pressed]]]
    [[:lda a] [:ldx b] [:sta b] [:stx a]]))

(defn when-held
  "Run `body` while `button` (:a :b :select :start :up :down :left
  :right) is down."
  [button & body]
  [[:lda :pad/held]
   [:and [:imm (hw/buttons button)]]
   (gen/when-flag :not-zero body)])

(defn when-pressed
  "Run `body` on the frame `button` goes down (once per press)."
  [button & body]
  [[:lda :pad/pressed]
   [:and [:imm (hw/buttons button)]]
   (gen/when-flag :not-zero body)])

;; ---------------------------------------------------------------------------
;; States

(defn restart
  "Arrive in the current state afresh: its entry action runs again at the
  start of the next frame. (A transition to the state it's already in
  does nothing.) Its exit action doesn't run. Uses A."
  []
  [(gen/move :rt/state [:imm 0xFF])])

(defn transition
  "Ask for a transition to another state. It happens at the start of the
  next frame: the current state's :exit action runs, then the new state's
  :enter action, and its :update from then on. (Until then the rest of
  this frame's :update carries on as usual.)"
  [state]
  [[:lda [:imm (keyword "state" (name state))]]
   [:sta :rt/next]])

;; ---------------------------------------------------------------------------
;; Sprites
;;
;; The PPU draws up to 64 sprites, each described by 4 bytes: Y, tile,
;; attributes (which palette, flipping), X. The game keeps its own copy of
;; those 256 bytes at :oam, and the NMI handler sends the copy to the PPU
;; every frame. Each frame the game draws its sprites into the copy from
;; the start; :rt/oam-next is where the next one goes.

(defn metasprite
  "Draw a character made of several sprites that move together. `x` and
  `y` are where its top left is (`src` operands, one byte each), and
  `pieces` are [tile dx dy] or [tile dx dy attributes]: which tile goes
  how far right and down of there. Attributes are the sprite palette (0
  to 3), plus 0x40 to flip it left-right and 0x80 upside down.

  The loop over the pieces runs when the ROM is built: the NES gets the
  instructions for each piece written out. Uses A and X; or with
  {:with :y}, A and Y, leaving X alone, for when `x` and `y` are entries
  in a table of objects that X is the index into (see gen/indexed)."
  ([x y pieces] (metasprite x y pieces {}))
  ([x y pieces {:keys [with] :or {with :x}}]
   (let [[load transfer] (case with :x [:ldx :txa] :y [:ldy :tya])]
     [[load :rt/oam-next]
      (for [[i [tile dx dy attributes]] (map-indexed vector pieces)
            :let [at (fn [field] [:+ :oam (+ (* 4 i) field)])]]
        [(gen/with-operand :lda y) (when-not (zero? dy) [[:clc] [:adc [:imm dy]]]) [:sta (at 0) with]
         [:lda [:imm tile]]                                                        [:sta (at 1) with]
         [:lda [:imm (or attributes 0)]]                                           [:sta (at 2) with]
         (gen/with-operand :lda x) (when-not (zero? dx) [[:clc] [:adc [:imm dx]]]) [:sta (at 3) with]])
      [transfer]
      [:clc]
      [:adc [:imm (* 4 (count pieces))]]
      [:sta :rt/oam-next]])))

(defn when-room
  "Run `body`, which draws `n` sprites, if there's room for them: so if the sprites
  are all used, this picture isn't drawn. Without it, drawing more than 64
  starts again from the first, and what was drawn first disappears.

    (when-room 4 (metasprite :bat/x :bat/y bat))

  For a game that can have a crowd on the screen: draw what matters most first, and
  put this round the rest. It costs a few bytes each time, so a game that can't have so many needn't.
  (It stops at 63: after the 64th, :rt/oam-next would be 0, as if there were none.) Uses A."
  [n & body]
  (when-not (<= 1 n 63)
    (throw (ex-info (str "There's never room for " n " sprites: 1 to 63") {:n n})))
  [[:lda :rt/oam-next]
   [:cmp [:imm (- 256 (* 4 n))]]
   (gen/when-flag :no-carry body)])

(defn animated
  "Draw one of several pictures, taking turns: `frames` is a vector of
  1, 2 or 4 sets of pieces (as for `metasprite`), each shown for `:every`
  frames (a power of two; default 8) before the next. They all change in
  step, with the frame count. Other options are `metasprite`'s."
  ([x y frames] (animated x y frames {}))
  ([x y frames {:keys [every] :or {every 8} :as options}]
   (let [n (count frames)
         shifts {1 0, 2 1, 4 2, 8 3, 16 4, 32 5, 64 6}
         done (asm/genlabel "drawn")]
     (when-not (and (#{1 2 4} n) (shifts every))
       (throw (ex-info "animated takes 1, 2 or 4 frames, and :every a power of two up to 64" {:frames n :every every})))
     (if (= 1 n)
       (metasprite x y (first frames) options)
       [[:lda :rt/frame]
        (repeat (shifts every) [:lsr :a])
        [:and [:imm (dec n)]]             ; which picture: 0 to n-1
        (for [[i pieces] (map-indexed vector frames)]
          [[:cmp [:imm i]]
           (gen/when-flag :equal
                          (metasprite x y pieces options)
                          [:jmp done])])
        [:label done]]))))

(defn sprite
  "Draw one 8x8 sprite: (sprite {:x :ball/x :y :ball/y :tile 5})."
  [{:keys [x y tile attributes]}]
  (metasprite x y [[tile 0 0 attributes]]))

(defn picture
  "The pieces (for `metasprite`) of a picture that's `width` tiles wide,
  whose tiles are in the cartridge in reading order from `first-tile`
  (as cartridj.chr/tiles cuts a picture up)."
  ([first-tile width height] (picture first-tile width height 0))
  ([first-tile width height attributes]
   (vec (for [row (range height), col (range width)]
          [(+ first-tile (* row width) col) (* 8 col) (* 8 row) attributes]))))

(def ^:private hide-unused-sprites
  (sub/sub
   :hide-unused-sprites
   "Move every sprite after the ones drawn this frame off the bottom of
  the screen (a Y of 240 or more), which is the only way to hide one."
   [[:ldx :rt/oam-next]
    [:lda [:imm 0xFF]]
    (gen/do-while :not-zero              ; until X wraps round to 0
                  [:sta :oam :x]
                  [:inx] [:inx] [:inx] [:inx])]))

;; ---------------------------------------------------------------------------
;; The background

(defn tile-address
  "The video memory address of the background tile at column `col` (0 to
  31) and row `row` (0 to 29)."
  [col row]
  (+ (:nametable-0 hw/video) (* 32 row) col))

(defn- set-video-address [addr]
  [[:lda [:imm (bit-shift-right addr 8)]] [:sta :ppuaddr]
   [:lda [:imm (bit-and addr 0xFF)]]      [:sta :ppuaddr]])

(defn queue
  "Ask for some tiles to be written to the background at the next
  vertical blank, starting at `address` (see `tile-address`) and going
  right. Each of `tiles` is a `src` operand ([:imm 5], :some-variable),
  or a sequence of instructions that leaves the tile number in A without
  changing X:

    (queue (tile-address 17 2)
           [[:lda :score] [:clc] [:adc [:imm zero-tile]]])

  The queue holds 64 bytes a frame (3 per call, plus 1 per tile), and
  nothing checks that it isn't overfilled. Uses A and X."
  [address & tiles]
  (let [put (fn [load] [load [:sta :video-queue :x] [:inx]])]
    [[:ldx :rt/queue-end]
     (put [:lda [:imm (bit-shift-right address 8)]])
     (put [:lda [:imm (bit-and address 0xFF)]])
     (put [:lda [:imm (count tiles)]])
     (for [tile tiles]
       ;; a sequence of instructions starts with an instruction (a vector)
       (put (if (and (sequential? tile) (sequential? (first tile)))
              tile
              [:lda tile])))
     [:stx :rt/queue-end]]))

(defn at
  "Inside `draw-screen`: move to column `col`, row `row`. Tiles written
  to :ppudata from then on go there, left to right. Uses A."
  [col row]
  (set-video-address (tile-address col row)))

(defn text
  "Inside `draw-screen`: write `string` at column `col`, row `row`, with
  cartridj.font (whose tiles must be the cartridge's first ones).
  Uses A."
  [col row string]
  [(at col row)
   ;; consecutive equal characters need A loaded only once
   (for [run (partition-by identity (font/encode string))]
     [[:lda [:imm (first run)]]
      (repeat (count run) [:sta :ppudata])])])

(defn load-colors
  "Inside `draw-screen`: change the palettes to the colors in the table at `label`, all
  32 of them (see cartridj.palette/palettes). `:count 16` is the background's alone, and
  `:from` (an operand) how far into the table they start, for a table with several sets.
  The colors a game starts with are its :palettes, and the label of those is :palettes. Uses A, X and Y."
  ([label] (load-colors label {}))
  ([label {:keys [from count] :or {from [:imm 0] count 32}}]
   [(set-video-address (:palettes hw/video))
    (gen/with-operand :ldx from)
    [:ldy [:imm count]]
    (gen/do-while :not-equal
                  [:lda label :x]
                  [:sta :ppudata]
                  [:inx]
                  [:dey])]))

(defn clear-background
  "Inside `draw-screen`: fill the whole background with tile 0, in its
  first palette. Uses A, X and Y."
  []
  [(set-video-address (:nametable-0 hw/video))
   [:lda [:imm 0]]
   ;; 1024 bytes: 960 tiles, then the 64 bytes that choose palettes
   (gen/times 1024 [:sta :ppudata])])

(def ^:private unpack-to-video
  (sub/sub
   :unpack-to-video
   "Write packed bytes (see cartridj.screen/pack) to video memory,
  from wherever PPUADDR points. :rt/pointer points at the packed bytes:
  pairs of a count and a value, ending with a count of 0."
   (let [done (asm/genlabel "unpacked")]
     [(gen/forever
       [:ldy [:imm 0]]
       [:lda [:ind :rt/pointer] :y]         ; how many
       [:beq done]                          ; none: that's the end
       [:tax]
       [:iny]
       [:lda [:ind :rt/pointer] :y]         ; of what
       (gen/do-while :not-zero
                     [:sta :ppudata]
                     [:dex])
       (gen/add16 :rt/pointer [:imm 2]))
      [:label done]])))

(defn background
  "Inside `draw-screen`: draw the whole background from the screen called
  `name` (one of the game's :screens), tiles and palettes both. Uses A, X
  and Y."
  [name]
  [(set-video-address (:nametable-0 hw/video))
   (gen/move16 :rt/pointer [:imm (keyword "screen" (clojure.core/name name))])
   (call unpack-to-video)
   ;; a screen doesn't scroll
   (gen/move16 :camera/x [:imm 0])
   (gen/move :scroll/on [:imm 0])
   ;; and from now on, this is the screen `solid-at` asks about
   (gen/move16 :rt/map [:imm (keyword "solid" (clojure.core/name name))])])

(defn banked-background
  "What `background` does, for a screen with a :bank (see `program`)."
  [name]
  (let [n (clojure.core/name name)]
    [(set-video-address (:nametable-0 hw/video))
     (gen/move16 :rt/pointer [:imm (keyword "banked-screen" n)])
     [:lda [:imm (keyword "screen-bank" n)]]
     [:jsr :unpack-from-bank]
     (gen/move16 :camera/x [:imm 0])
     (gen/move :scroll/on [:imm 0])
     (gen/move16 :rt/map [:imm (keyword "solid" n)])]))

(defn- unpack-from-bank
  "`unpack-to-video` for bytes in the bank numbered in A. It's for a program's last bank, as it
  switches banks with `switch-bank`."
  [switch-bank]
  [[:label :unpack-from-bank]
   switch-bank
   [:label :unpack-from-bank-run]
   [:ldy [:imm 0]]
   [:lda [:ind :rt/pointer] :y]
   [:beq :unpack-from-bank-done]
   [:tax]
   [:iny]
   [:lda [:ind :rt/pointer] :y]
   [:label :unpack-from-bank-again]
   [:sta :ppudata]
   [:dex]
   [:bne :unpack-from-bank-again]
   (gen/add16 :rt/pointer [:imm 2])
   [:jmp :unpack-from-bank-run]
   [:label :unpack-from-bank-done]
   [:lda [:imm 0]]
   switch-bank
   [:rts]])

;; ---------------------------------------------------------------------------
;; Bumping into the background
;;
;; Each screen and level comes with a map of what kind of block is where
;; (cartridj.screen/kinds): 16 bytes for each column of blocks, top
;; to bottom (the 15 rows of the screen, then one that's solid). So the byte
;; for the pixel at x, y is at (x / 16) * 16 + y / 16, and (x / 16) * 16 is
;; x with its low four bits cleared: no multiplying, even when x is a
;; position on a level thousands of pixels wide.

(def solid-at
  (sub/sub
   :solid-at
   "What kind of block is at a pixel? Give its x (16 bits: a position on
  the level) in :rt/px, and its y in Y. Afterwards A is the kind (see
  cartridj.screen/kinds), and the zero flag is set if it's empty.
  Changes A and Y, and leaves X alone, so it can be asked about an object
  while X is the object's slot."
   [[:lda :rt/px]
    [:and [:imm 0xF0]]                  ; (x / 16) * 16
    [:clc]
    [:adc :rt/map]
    [:sta :rt/cursor]
    [:lda [:+ :rt/px 1]]
    [:adc [:+ :rt/map 1]]
    [:sta [:+ :rt/cursor 1]]
    [:tya]
    [:lsr :a] [:lsr :a] [:lsr :a] [:lsr :a]   ; y / 16
    [:tay]
    [:lda [:ind :rt/cursor] :y]]))

(defn on-kinds
  "After `probe` (or `solid-at`), with the kind of block in A: run `then`
  if it's one of `kinds` (:empty :solid :one-way :ladder :ladder-top: see
  cartridj.screen/kinds), otherwise `else`."
  ([kinds then] (on-kinds kinds then nil))
  ([kinds then else]
   (let [yes (asm/genlabel "kind")
         done (asm/genlabel "kinded")]
     [(for [k kinds]
        [[:cmp [:imm (or (screen/kinds k)
                         (throw (ex-info (str "Unknown kind of block " (pr-str k)) {:kind k})))]]
         [:beq yes]])
      else
      [:jmp done]
      [:label yes]
      then
      [:label done]])))

(def landable
  "The kinds of block that something falling lands on."
  [:solid :one-way :ladder-top])

(defn probe
  "Ask `solid-at` about the pixel `dx` right and `dy` down from the point
  x, y. x is a one-byte operand (a position on a screen) or a 16-bit one
  made with gen/pair or gen/wide (a position on a level); y is one byte.
  The kind is left in A, as for `solid-at`. Uses A and Y, not X."
  [x dx y dy]
  [(gen/with-operand :lda (gen/lo x)) [:clc] [:adc [:imm (bit-and dx 0xFF)]] [:sta :rt/px]
   (if (gen/pair? x)
     (gen/with-operand :lda (gen/hi x))
     [:lda [:imm 0]])
   [:adc [:imm (if (neg? dx) 0xFF 0)]]  ; (a step to the left borrows from the high byte)
   [:sta [:+ :rt/px 1]]
   (gen/with-operand :lda y) [:clc] [:adc [:imm (bit-and dy 0xFF)]] [:tay]
   (call solid-at)])

(defn draw-screen
  "Run `body` with the picture and the NMI turned off, so it can write as
  much to the background as it likes (with `clear-background`, `text`,
  `at` and writes to :ppudata). The picture comes back on at the next
  vertical blank. For :enter code; the screen is blank meanwhile."
  [& body]
  [[:lda [:imm 0]]
   [:sta :rt/ctrl]                      ; (what the runtime writes to PPUCTRL)
   [:sta :ppuctrl]                      ; NMI off: it would use PPUADDR too
   [:sta :ppumask]                      ; picture off
   [:sta :rt/queue-end]                 ; anything queued was for the old screen
   [:bit :ppustatus]                    ; make PPUADDR expect a high byte
   body
   [:lda [:imm :ctrl-base]]
   [:sta :rt/ctrl]
   [:sta :ppuctrl]])                    ; NMI back on; it turns the picture on

;; ---------------------------------------------------------------------------
;; Levels wider than the screen
;;
;; The PPU has room for two screens' worth of background, side by side (with
;; the cartridge wired for 'vertical mirroring'): 64 tiles across, or 32
;; blocks. The picture can start anywhere in that, and wraps round from the
;; right edge to the left. So a level wider than that is drawn as a ring:
;; the 32 columns of blocks around the camera are in the PPU, and as the
;; camera moves right, the column that's fallen furthest behind is redrawn
;; with the next one ahead (and the other way going left). The columns
;; being changed are well off screen, 8 blocks either side of it.
;;
;; A column takes too long to work out in vertical blank, so the main loop
;; prepares it in a buffer (`prepare-column`: its 30 tiles, and the 8
;; palette bytes for it and its neighbour), and the NMI handler copies the
;; buffer into the PPU (`flush-column`). One column a frame is plenty: the
;; camera would have to move 16 pixels a frame to need more.
;;
;; The level's data is worked out when the ROM is built
;; (cartridj.screen/level); the game names it with `level` and
;; moves the camera with `follow`.

(def ^:private prepare-column
  (sub/sub
   :prepare-column
   "Work out the column of blocks :column/col into the column buffer: its
  tiles (from the level's metatile numbers and the metatile tables), its
  palette bytes, and where in the PPU they go. Uses A, X and Y."
   [;; where the column's metatile numbers are: ids + col * 16 (the high
    ;; byte first: shifting right would lose the carry from adding the low)
    [:lda :column/col] [:lsr :a] [:lsr :a] [:lsr :a] [:lsr :a] [:sta :rt/temp]
    [:lda :column/col] [:asl :a] [:asl :a] [:asl :a] [:asl :a]
    [:clc] [:adc :scroll/ids] [:sta :rt/pointer]
    [:lda :rt/temp] [:adc [:+ :scroll/ids 1]] [:sta [:+ :rt/pointer 1]]
    ;; each block's four tiles: two in the left tile column, two in the
    ;; right. Written out row by row when the ROM is built, so no counting.
    (for [row (range 15)]
      [[:ldy [:imm row]] [:lda [:ind :rt/pointer] :y] [:tax]
       [:lda :metatiles/tl :x] [:sta [:+ :column-tiles (* 2 row)]]
       [:lda :metatiles/bl :x] [:sta [:+ :column-tiles (inc (* 2 row))]]
       [:lda :metatiles/tr :x] [:sta [:+ :column-tiles (+ 30 (* 2 row))]]
       [:lda :metatiles/br :x] [:sta [:+ :column-tiles (+ 31 (* 2 row))]]])
    ;; the palette bytes: 8 for each pair of columns, so at
    ;; attrs + (col / 2) * 8 = attrs + (col & $FE) * 4
    [:lda :column/col] [:lsr :a] [:lsr :a] [:lsr :a] [:lsr :a] [:lsr :a] [:lsr :a] [:sta :rt/temp]
    [:lda :column/col] [:and [:imm 0xFE]] [:asl :a] [:asl :a]
    [:clc] [:adc :scroll/attrs] [:sta :rt/pointer]
    [:lda :rt/temp] [:adc [:+ :scroll/attrs 1]] [:sta [:+ :rt/pointer 1]]
    (for [i (range 8)]
      [[:ldy [:imm i]] [:lda [:ind :rt/pointer] :y] [:sta [:+ :column-attrs i]]])
    ;; where it goes: the first nametable ($2000) or the second ($2400),
    ;; by the column's fifth bit; two tiles across for each block
    [:lda :column/col] [:and [:imm 15]] [:asl :a] [:sta :column/ppu]
    [:lda :column/col] [:and [:imm 16]] [:lsr :a] [:lsr :a] [:ora [:imm 0x20]] [:sta [:+ :column/ppu 1]]
    ;; and its palette bytes: $23C0 (or $27C0) + the block column / 2
    [:lda :column/col] [:and [:imm 15]] [:lsr :a] [:ora [:imm 0xC0]] [:sta :column/attr]
    (gen/move :column/pending [:imm 1])]))

(def ^:private flush-column
  (sub/sub
   :flush-column
   "Copy the column buffer into the PPU: in vertical blank (the NMI
  handler does it), or with the picture off. Uses A and X."
   [;; PPUCTRL bit 2: each write to PPUDATA steps down a row, not across
    [:lda :rt/ctrl] [:ora [:imm 0x04]] [:sta :ppuctrl]
    (for [half [0 1]]
      [[:lda [:+ :column/ppu 1]] [:sta :ppuaddr]
       [:lda :column/ppu] (when (= half 1) [[:clc] [:adc [:imm 1]]]) [:sta :ppuaddr]
       [:ldx [:imm (* 30 half)]]
       (gen/do-while :not-equal
                     [:lda :column-tiles :x] [:sta :ppudata]
                     [:inx]
                     [:cpx [:imm (+ 30 (* 30 half))]])])
    [:lda :rt/ctrl] [:sta :ppuctrl]
    ;; the palette bytes, one for each 32-pixel row
    (for [ar (range 8)]
      [[:lda [:+ :column/ppu 1]] [:clc] [:adc [:imm 3]] [:sta :ppuaddr]
       [:lda :column/attr] [:clc] [:adc [:imm (* 8 ar)]] [:sta :ppuaddr]
       [:lda [:+ :column-attrs ar]] [:sta :ppudata]])
    (gen/move :column/pending [:imm 0])]))

(def ^:private ring-start
  (sub/sub
   :ring-start
   "Where the ring of drawn columns should start, for where the camera is:
  8 columns left of it, but not before the level's start or so far that
  the ring would run off its end. Leaves it in A."
   [[:lda :camera/x] [:lsr :a] [:lsr :a] [:lsr :a] [:lsr :a] [:sta :rt/temp]
    [:lda [:+ :camera/x 1]] [:asl :a] [:asl :a] [:asl :a] [:asl :a] [:ora :rt/temp]   ; camera / 16
    [:sec] [:sbc [:imm 8]]
    (gen/when-flag :no-carry [:lda [:imm 0]])
    [:cmp :scroll/last]
    (gen/when-flag :carry [:lda :scroll/last])]))

(def ^:private scroll-step
  (sub/sub
   :scroll-step
   "Keep the ring of drawn columns around the camera: if it should have
  moved, prepare the column that comes into it. Uses A, X and Y."
   (let [done (asm/genlabel "scrolled")
         back (asm/genlabel "back")]
     [[:lda :scroll/on]
      [:beq done]
      (call ring-start)
      [:cmp :scroll/left]
      [:beq done]
      [:bcc back]
      ;; forward: the column 32 ahead of the ring's start replaces it
      [:lda :scroll/left] [:clc] [:adc [:imm 32]] [:sta :column/col]
      [:inc :scroll/left]
      (call prepare-column)
      [:jmp done]
      [:label back]
      [:dec :scroll/left]
      [:lda :scroll/left] [:sta :column/col]
      (call prepare-column)
      [:label done]])))

(defn- level-from
  "`level`, whose metatile numbers, palette bytes and kinds are at these addresses."
  [name ids attrs kinds]
  (let [n (clojure.core/name name)
        again (asm/genlabel "draw-column")]
    [(gen/move16 :scroll/ids [:imm ids])
     (gen/move16 :scroll/attrs [:imm attrs])
     (gen/move16 :rt/map [:imm kinds])
     (gen/move :scroll/last [:imm (keyword "level-last" n)])
     (call ring-start)
     [:sta :scroll/left]
     (gen/move :scroll/i [:imm 0])
     [:label again]
     [:lda :scroll/left] [:clc] [:adc :scroll/i] [:sta :column/col]
     (call prepare-column)
     (call flush-column)
     [:inc :scroll/i]
     [:lda :scroll/i]
     [:cmp [:imm 32]]
     [:bne again]
     (gen/move :scroll/on [:imm 1])]))

(defn level
  "Inside `draw-screen`: start the level called `name` (one of the game's
  :levels): draw the 32 columns around where the camera is (so set the
  camera first, with `follow`), and from then on keep drawing as it moves.
  Uses A, X and Y."
  [name]
  (let [n (clojure.core/name name)]
    (level-from name (keyword "level-ids" n) (keyword "level-attrs" n) (keyword "level-kinds" n))))

(defn- bank-to-ram
  "Copy `pages` times 256 bytes from `label`, in the bank numbered by the symbol `bank`, to RAM at `ram`."
  [label bank ram pages]
  [(gen/move16 :rt/pointer [:imm label])
   (gen/move16 :rt/cursor [:imm ram])
   (gen/move :rt/temp [:imm pages])
   (gen/do-while :not-zero
     [:ldx [:imm 0]]                       ; 256 bytes
     [:lda [:imm bank]]
     [:jsr :copy-from-bank]
     [:inc [:+ :rt/pointer 1]] [:inc [:+ :rt/cursor 1]]
     [:dec :rt/temp])])

(defn banked-level
  "Inside `draw-screen`: what `level` does, for a level with a :bank (see `program`). The whole of it
  is copied to RAM at address `ram` and used from there, so `change-block` can change it, as with
  `changeable-level`, and starting it again puts everything back. `a-level` is the level itself (from
  cartridj.screen/level). It takes 36 bytes for each column of blocks, rounded up to 256: the cartridge's
  RAM, which has to be on already (cartridj.mmc3/turn-on-ram). Uses A, X and Y."
  [name {:keys [columns]} ram]
  (let [n (clojure.core/name name)
        size (* 16 columns)
        pages (quot (+ (* 36 columns) 255) 256)]
    (when (> pages 32)
      (throw (ex-info (str "The level " n " is too wide to keep in 8 KB of RAM: " columns " columns") {:columns columns})))
    [(bank-to-ram (keyword "banked-level" n) (keyword "level-bank" n) ram pages)
     (level-from name (+ ram size) (+ ram (* 2 size)) ram)]))

(defn banked-tall-level
  "Inside `draw-screen`: what cartridj.tall/start does (which see, for `top` and `mirror`), for the one of the :tall-levels
  called `name`, which has a :bank (see `program`). `a-level` is the level itself. It's copied to the start of the cartridge's
  RAM, which has to be on already (cartridj.mmc3/turn-on-ram), and used from there: 40 bytes for each row of the
  highest of them, rounded up to 256. Uses A, X and Y."
  [name {:keys [height] :as a-level} top & mirror]
  (let [n (clojure.core/name name)]
    [(bank-to-ram (keyword "banked-tall-level" n) (keyword "tall-bank" n) :tall-level/ram :tall-level/pages)
     (apply tall/start a-level top mirror)]))

(defn changeable-level
  "Inside `draw-screen`, right after (level name): copy the level's map from the ROM to RAM
  at address `ram`, and use that from now on, so that `change-block` can change it. `a-level` is
  the level itself (from cartridj.screen/level). It takes 32 bytes for each column of
  blocks, more than the NES has to spare, so it has to be the cartridge's RAM: see
  cartridj.mmc3/turn-on-ram. Starting the level again puts everything back. Uses A, X and Y."
  [name {:keys [columns]} ram]
  (let [n (clojure.core/name name)
        size (* 16 columns)]
    (when (> (* 2 size) 8192)
      (throw (ex-info (str "The level " n " is too wide to keep in 8 KB of RAM: " columns " columns") {:columns columns})))
    [(for [[from to] [["level-kinds" ram] ["level-ids" (+ ram size)]]
           :let [again (asm/genlabel "copy-level")]]
       [(gen/move16 :rt/pointer [:imm (keyword from n)])
        (gen/move16 :rt/cursor [:imm to])
        [:ldx [:imm (quot size 256)]]
        [:ldy [:imm 0]]
        [:label again]
        [:lda [:ind :rt/pointer] :y] [:sta [:ind :rt/cursor] :y]
        [:iny]
        [:bne again]
        [:inc [:+ :rt/pointer 1]] [:inc [:+ :rt/cursor 1]]
        [:dex]
        [:bne again]])
     (gen/move16 :rt/map [:imm ram])
     (gen/move16 :scroll/ids [:imm (+ ram size)])]))

(defn- other-map
  "Point :rt/cursor, which is at a block in one of a changeable level's maps, at the same block in
  the other. (They're a whole number of 256 bytes apart, as many as the level is wide.)"
  [from to]
  [[:lda [:+ :rt/cursor 1]]
   [:sec] [:sbc [:+ from 1]]
   [:clc] [:adc [:+ to 1]]
   [:sta [:+ :rt/cursor 1]]])

(defn when-block
  "On a `changeable-level` or a `banked-level`, whichever has been started: run `body` if the
  block at the pixel `dx` right and `dy` down from
  x, y (as for `probe`) is the one numbered `number` (see cartridj.screen/metatile-number).
  At the start of `body`, `change-block` can change it. Uses A and Y, not X."
  [number [x dx y dy] & body]
  [(probe x dx y dy)
   (other-map :rt/map :scroll/ids)
   [:lda [:ind :rt/cursor] :y]
   [:cmp [:imm number]]
   (gen/when-flag :equal body)])

(defn change-block
  "First thing inside `when-block`: make the block the one numbered `number`, of `kind` (:empty,
  :solid...). The picture isn't changed until `redraw-column`. Afterwards A is which column it's in.
  (It keeps its old palette.)"
  [number kind]
  [[:lda [:imm number]] [:sta [:ind :rt/cursor] :y]
   (other-map :scroll/ids :rt/map)
   [:lda [:imm (screen/kinds kind)]] [:sta [:ind :rt/cursor] :y]
   [:lda [:+ :rt/px 1]] [:asl :a] [:asl :a] [:asl :a] [:asl :a] [:sta :rt/temp]
   [:lda :rt/px] [:lsr :a] [:lsr :a] [:lsr :a] [:lsr :a] [:ora :rt/temp]])

(defn redraw-column
  "Draw the level's column of blocks numbered `column` (an operand, one near the camera) again, at the
  next vertical blank, and run `then`. There's only time for one column a frame, so if
  the camera's moving needs it this does nothing, and should be tried again. Put it
  after the camera has moved (`follow`), and once in an :update. Uses A, X and Y."
  [column & then]
  [(call ring-start)
   [:cmp :scroll/left]
   (gen/when-flag :equal
                  [[:lda column] [:sta :column/col]
                   (call prepare-column)
                   then])])

(defn follow
  "Point the camera at the level position `x` (16 bits: gen/pair or
  gen/wide), less `offset` pixels: so whatever's at x appears `offset`
  pixels from the screen's left edge. It stops at the ends of the level
  called `level-name`. Uses A."
  [x offset level-name]
  (let [most [:imm (keyword "camera-max" (clojure.core/name level-name))]]
    [[:sec]
     (gen/with-operand :lda (gen/lo x)) [:sbc [:imm offset]] [:sta :camera/x]
     (gen/with-operand :lda (gen/hi x)) [:sbc [:imm 0]] [:sta [:+ :camera/x 1]]
     (gen/when-flag :no-carry                ; before the level's start
                    (gen/move16 :camera/x [:imm 0]))
     (gen/compare16 :camera/x most)
     (gen/when-flag :carry                   ; past its end
                    (gen/move16 :camera/x most))]))

(defn on-screen
  "Run `body` if something at level position `x` (16 bits: gen/pair or
  gen/wide) is on the screen, with :rt/sx set to where across the screen
  it is. For drawing: (on-screen x (metasprite :rt/sx y pieces)). Things
  within 16 pixels of the right edge count as off it (their right half
  would wrap round to the left). Uses A."
  [x & body]
  [[:sec]
   (gen/with-operand :lda (gen/lo x)) [:sbc :camera/x] [:sta :rt/sx]
   (gen/with-operand :lda (gen/hi x)) [:sbc [:+ :camera/x 1]]
   ;; (when-flag, not plain branches: the body can be too long to branch over)
   (gen/when-flag :zero                  ; less than 256 pixels right of the camera
                  [:lda :rt/sx] [:cmp [:imm 241]]
                  (gen/when-flag :no-carry body))])

(defn sprite-text
  "Draw a row of tiles as sprites, at a fixed place on the screen: for
  words and numbers that stay put while the background scrolls. Each of
  `tiles` is a tile number, or instructions that leave one in A (and
  leave X alone). Uses A and X."
  [x y tiles palette]
  [[:ldx :rt/oam-next]
   (for [[i t] (map-indexed vector tiles)
         :let [at (fn [field] [:+ :oam (+ (* 4 i) field)])]]
     [[:lda [:imm y]] [:sta (at 0) :x]
      (if (number? t) [:lda [:imm t]] t) [:sta (at 1) :x]
      [:lda [:imm palette]] [:sta (at 2) :x]
      [:lda [:imm (+ x (* 8 i))]] [:sta (at 3) :x]])
   [:txa]
   [:clc]
   [:adc [:imm (* 4 (count tiles))]]
   [:sta :rt/oam-next]])

;; ---------------------------------------------------------------------------
;; Random numbers

(def random
  (sub/sub
   :random
   "A random byte, in A (and the flags are set from it). Uses Y.

  It's a 'linear feedback shift register': 16 bits (:rt/seed) shifted
  left 8 times, with some bits flipped whenever a 1 falls out. The
  numbers repeat after 65,535 calls, in an order with no obvious pattern.
  The seed must never be 0 (it would stay 0)."
   [[:ldy [:imm 8]]
    [:lda :rt/seed]
    (gen/do-while :not-zero
                  [:asl :a]
                  [:rol [:+ :rt/seed 1]]
                  (gen/when-flag :carry
                                 [:eor [:imm 0x39]])
                  [:dey])
    [:sta :rt/seed]
    [:cmp [:imm 0]]]))

(defn stir-random
  "Mix the frame count into the random numbers. Do it when the player
  presses something: nobody presses Start on exactly the same frame
  twice, so each game gets different numbers. Uses A."
  []
  [[:lda :rt/frame]
   [:eor :rt/seed]
   [:ora [:imm 1]]                      ; never 0
   [:sta :rt/seed]])

;; ---------------------------------------------------------------------------
;; The program around the game

(defn- runtime-variables [state-names]
  [[:rt {:frame     :u8
         :ready     :bool                ; the main loop has finished a frame
         :mask      :u8                  ; what the NMI writes to PPUMASK
         :state     [:enum (assoc (zipmap (range) state-names) 0xFF :none)]
         :next      [:enum (zipmap (range) state-names)]
         :oam-next  :u8
         :queue-end :u8
         :seed      :u16
         :pointer   :u16                 ; for reading tables in the ROM
         :map       :u16                 ; the current screen's map of what's solid
         :ctrl      :u8                  ; what the runtime writes to PPUCTRL
         :px        :u16                 ; the pixel solid-at asks about
         :cursor    :u16                 ; where in the map solid-at looks
         :sx        :u8                  ; a position on the screen (see on-screen)
         :temp      :u8                  ; scratch, for the runtime's own routines
         :slot      :u8                  ; the object being looked at (see cartridj.objects)
         :turn      :u8                  ; which object is drawn first this frame (see objects/each-rotating)
         :temp2     :u8                  ; more scratch
         :old       :u16.8}]             ; a position to go back to (see cartridj.platformer)
   [:camera {:x :u16}]                   ; the level's x at the screen's left edge
   [:scroll {:on :bool :left :u8 :last :u8 :i :u8 :ids :u16 :attrs :u16}]   ; see `level`
   [:column {:pending :bool :col :u8 :ppu :u16 :attr :u8}]
   [:column-tiles [:array 60 :u8] {:hide true}]
   [:column-attrs [:array 8 :u8] {:hide true}]
   [:pad {:held     [:bits hw/button-bits]
          :pressed  [:bits hw/button-bits]
          :previous [:bits hw/button-bits]}]
   ;; the copy of sprite memory: a whole page, and $0200 by convention
   [:oam [:array 256 :u8] {:at 0x0200 :hide true}]
   [:video-queue [:array 64 :u8] {:hide true}]])

(defn- wait-for-vblank []
  (gen/do-while :positive
                [:bit :ppustatus]))

(defn- reset-code [initial]
  [[:label :reset]
   [:sei]                               ; no interrupts while setting up
   [:cld]                               ; decimal mode off (the NES has none)
   [:ldx [:imm 0x40]] [:stx :apu-frame] ; turn off the sound chip's interrupt
   [:ldx [:imm 0xFF]] [:txs]            ; the stack starts at $01FF
   [:inx]
   [:stx :ppuctrl]                      ; NMI off
   [:stx :ppumask]                      ; picture off
   [:stx :dmc-freq]                     ; sample interrupts off
   [:lda [:imm 0x0F]] [:sta :snd-chn]   ; the four sound channels on

   ;; The PPU needs about two frames to warm up. Meanwhile, clear all
   ;; 2 KB of RAM (it holds garbage at power on) and hide the sprites.
   (wait-for-vblank)
   (gen/fill 0x0000 0x800 [:imm 0])
   (gen/fill :oam 256 [:imm 0xFF])
   (wait-for-vblank)

   ;; Copy the 32 palette colors to video memory.
   (set-video-address (:palettes hw/video))
   [:ldx [:imm 0]]
   (gen/do-while :not-equal
                 [:lda :palettes :x]
                 [:sta :ppudata]
                 [:inx]
                 [:cpx [:imm 32]])

   (gen/move :rt/mask [:imm 0x1E])      ; show background and sprites
   [:lda [:imm :ctrl-base]] [:sta :rt/ctrl] ; NMI on, and which pattern tables (see `program`)
   ;; In no state yet, with a transition to the initial state waiting: so
   ;; the first frame begins by running its entry action.
   (gen/move :rt/state [:imm 0xFF])
   (gen/move :rt/next [:imm (keyword "state" (name initial))])
   (gen/move16 :rt/seed [:imm 0xC0DE])

   [:lda [:imm :ctrl-base]]
   [:sta :ppuctrl]])                    ; NMI on

(defn- dispatch
  "Call the subroutine in `subs` (in state order) for the state in
  :rt/state. With a handful of states, comparing against each in turn is
  as good as anything cleverer."
  [subs]
  (let [done (asm/genlabel "dispatched")]
    [[:lda :rt/state]
     (for [[i s] (map-indexed vector subs)]
       [[:cmp [:imm i]]
        (gen/when-flag :equal
                       (call s)
                       [:jmp done])])
     [:label done]]))

;; ---------------------------------------------------------------------------
;; Music
;;
;; A song (cartridj.sound/song) is a table of notes in the ROM. Each
;; frame the player counts down the current note's frames; at 0 it reads
;; the next note and gives it to the triangle channel, which then plays it
;; by itself until told otherwise.
;;
;; That's the player for a game whose songs are all plain lists of notes. One with
;; a song in several parts has cartridj.music's instead. They're started and
;; stopped the same way.

(def ^:private music-step
  (sub/sub
   :music-step
   "Play the song, if there is one: count down this note, and at its end
  start the next. Uses A and Y."
   (let [done (asm/genlabel "played")
         again (asm/genlabel "next-note")
         rest (asm/genlabel "rest")]
     [[:lda :music/on]
      [:beq done]
      [:dec :music/wait]
      [:bne done]
      [:label again]
      [:ldy [:imm 0]]
      [:lda [:ind :music/at] :y]           ; how long
      (gen/when-flag :zero                 ; the end: back to the start
                     (gen/move16 :music/at :music/start)
                     [:jmp again])
      [:sta :music/wait]
      [:iny]
      [:lda [:ind :music/at] :y]           ; the timer's low byte
      [:sta :rt/temp]
      [:iny]
      [:lda [:ind :music/at] :y]           ; its high byte, or $FF for a rest
      [:cmp [:imm 0xFF]]
      [:beq rest]
      [:tay]
      ;; $4008: keep sounding until told otherwise (bit 7, and the most
      ;; it can count); then the pitch. Writing $400B starts the note.
      [:lda [:imm 0xFF]] [:sta :triangle]
      [:lda :rt/temp] [:sta [:+ :triangle 2]]
      [:sty [:+ :triangle 3]]
      (gen/add16 :music/at [:imm 3])
      [:jmp done]
      [:label rest]
      ;; silence: a count of 0, which takes effect on the write to $400B
      [:lda [:imm 0x80]] [:sta :triangle]
      [:lda [:imm 0]] [:sta [:+ :triangle 3]]
      (gen/add16 :music/at [:imm 3])
      [:label done]])))

(defn play-song
  "Start the song called `name` (one of the game's :songs), from its
  beginning. It repeats until `stop-music`. Uses A."
  [name]
  (let [label (keyword "song" (clojure.core/name name))]
    [(gen/move16 :music/at [:imm label])
     (gen/move16 :music/start [:imm label])
     (gen/move :music/wait [:imm 1])
     (gen/move :music/on [:imm 1])]))

(defn stop-music
  "Stop the song, and silence the triangle channel. (The player for songs in
  parts silences the others, when it's next run.) Uses A."
  []
  [(gen/move :music/on [:imm 0])
   [:lda [:imm 0x80]] [:sta :triangle]
   [:lda [:imm 0]] [:sta [:+ :triangle 3]]])

(defn- main-loop [exits enters updates music levels? two-pads?]
  [[:label :main]
   (call read-pad)
   (when two-pads? (call read-pad-2))
   (when music (call music))

   ;; a transition was asked for: leave one state, arrive in the other
   [:lda :rt/next]
   [:cmp :rt/state]
   (gen/when-flag :not-equal
                  (when exits (dispatch exits))
                  (gen/move :rt/state :rt/next)
                  (dispatch enters))

   (gen/move :rt/oam-next [:imm 0])
   (dispatch updates)
   ;; (after the update, which moves the camera)
   (when levels? (call scroll-step))
   (call hide-unused-sprites)

   ;; Tell the NMI handler this frame's sprites and queue are complete,
   ;; then wait for it to count the frame.
   (gen/move :rt/ready [:imm 1])
   [:lda :rt/frame]
   [:label :wait-for-frame]
   [:cmp :rt/frame]
   [:beq :wait-for-frame]
   [:jmp :main]])

(defn- split-scroll
  "The end of the NMI handler, for a game with a :split (see `program`): the picture
  starts scrolled to the split's own :x, and if a level is showing, `split-irq` is
  to come at its :line. The camera is copied for it, since by then the main
  loop may have moved it on, for the next frame."
  [{:keys [line x]}]
  [mmc3/no-interrupt
   [:lda :scroll/on]
   (gen/if-flag :zero
                [[:lda :rt/ctrl] [:sta :ppuctrl]
                 [:lda [:imm 0]] [:sta :ppuscroll] [:sta :ppuscroll]]
                [(gen/move :split/x :camera/x)
                 [:lda [:+ :camera/x 1]] [:and [:imm 1]] [:sta :split/side]
                 [:lda [:+ x 1]] [:and [:imm 1]] [:ora :rt/ctrl] [:sta :ppuctrl]
                 [:lda x] [:sta :ppuscroll]
                 [:lda [:imm 0]] [:sta :ppuscroll]
                 (mmc3/interrupt-after (dec line))])])

(defn- split-irq
  "The interrupt handler for a game with a :split: scroll the rest of the picture to
  the camera. It comes at the end of the line two above the split's. What's written to
  PPUSCROLL counts from the next line on (except its low three bits, which count
  at once), so this waits, to write it well along the line in between."
  []
  (let [wait (asm/genlabel "wait")
        done (asm/genlabel "split")]
    [[:label :irq]
     [:pha]
     mmc3/no-interrupt
     [:lda :rt/ctrl]
     [:beq done]                         ; in the middle of draw-screen: leave the PPU alone
     [:txa] [:pha]
     [:ldx [:imm 9]]
     [:label wait] [:dex] [:bne wait]
     [:lda :rt/ctrl] [:ora :split/side] [:sta :ppuctrl]
     [:bit :ppustatus]
     [:lda :split/x] [:sta :ppuscroll]
     [:lda [:imm 0]] [:sta :ppuscroll]
     [:pla] [:tax]
     [:label done]
     [:pla]
     [:rti]]))

(defn- nmi [levels? split tall?]
  [[:label :nmi]
   [:pha] [:txa] [:pha] [:tya] [:pha]   ; the main loop was using these

   [:lda :rt/ready]
   (gen/when-flag :not-zero
     ;; sprites: copy the page at :oam to the PPU's sprite memory
                  [:lda [:imm 0]] [:sta :oamaddr]
                  [:lda [:imm [:hi :oam]]] [:sta :oamdma]

     ;; a column of a level coming into view (see `level`)
                  (when levels?
                    [[:lda :column/pending]
                     (gen/when-flag :not-zero (call flush-column))])
                  (when tall?
                    [[:lda :tall/pending]
                     (gen/when-flag :not-zero (call tall/flush-row))])

     ;; the queue: entries of address (high, low), count, then the tiles
                  [:bit :ppustatus]
                  [:ldx [:imm 0]]
                  [:label :flush-queue]
                  [:cpx :rt/queue-end]
                  (gen/when-flag :no-carry           ; X < the end: there's another entry
                                 [:lda :video-queue :x] [:sta :ppuaddr] [:inx]
                                 [:lda :video-queue :x] [:sta :ppuaddr] [:inx]
                                 [:ldy :video-queue :x] [:inx]
                                 (gen/do-while :not-zero
                                               [:lda :video-queue :x] [:sta :ppudata] [:inx]
                                               [:dey])
                                 [:jmp :flush-queue])
                  [:lda [:imm 0]]
                  [:sta :rt/queue-end]
                  [:sta :rt/ready])

   ;; Writing PPUADDR moves where the picture is drawn from: put it back,
   ;; to where the camera is. Its x's low byte is the scroll, and its next
   ;; bit picks which of the two screens' worth of background (nametables,
   ;; side by side: see `level`) the picture starts in.
   [:bit :ppustatus]
   (let [camera (if split
                  (split-scroll split)
                  [[:lda [:+ :camera/x 1]]
                   [:and [:imm 1]]
                   [:ora :rt/ctrl]
                   [:sta :ppuctrl]
                   [:lda :camera/x] [:sta :ppuscroll]
                   [:lda [:imm 0]] [:sta :ppuscroll]])]
     (if tall?
       [[:lda :tall/on]
        (gen/if-flag :zero camera [(when split mmc3/no-interrupt) tall/show])]
       camera))
   [:lda :rt/mask] [:sta :ppumask]

   [:inc :rt/frame]

   [:pla] [:tay] [:pla] [:tax] [:pla]
   [:rti]])

(def ^:private irq
  [[:label :irq]
   [:rti]])

(defn copy-from-bank
  "Copy `n` bytes (1 to 256) from table `label` in bank `bank` (a name
  from :bank-tables) to the RAM at `to` (a variable's name). For code that
  runs with the NMI off, such as inside `draw-screen`. Changes A, X and Y,
  and :rt/pointer and :rt/cursor."
  [bank label to n]
  [(gen/move16 :rt/pointer [:imm label])
   (gen/move16 :rt/cursor [:imm to])
   [:ldx [:imm (mod n 256)]]
   [:lda [:imm (keyword "bank" (clojure.core/name bank))]]
   [:jsr :copy-from-bank]])

(defn show-tiles
  "Draw the background from the tiles called `name` in the program's
  :tile-banks from now on, or from its `:tiles` if that's nil. For code
  that runs with the picture off, such as inside `draw-screen`. `mapper`
  is the program's: :mmc1 (the default) or :mmc3."
  ([name] (show-tiles name :mmc1))
  ([name mapper]
   [[:lda [:imm (if name (keyword "tiles" (clojure.core/name name)) 0)]]
    (sub/call (if (= :mmc3 mapper) mmc3/select-tiles mmc1/select-tiles))]))

(defn- tile-bank-bytes
  "The CHR ROM for :tile-banks, after the first 8 KB: 4 KB each, and filled out
  with empty ones to a size the cartridge can be."
  [tile-banks]
  (let [wanted (+ 2 (count tile-banks))
        total (first (filter #(>= % wanted) [4 8 16 32]))]
    (when-not total
      (throw (ex-info (str "There's room for 30 :tile-banks, not " (count tile-banks)) {})))
    (doseq [[bank-name tiles] tile-banks]
      (when (> (count tiles) 256)
        (throw (ex-info (str "The :tile-banks' " (pr-str bank-name) " has " (count tiles) " tiles, and there's room for 256") {}))))
    (into []
          (mapcat (fn [pair]
                    (chr/bank (mapcat (fn [[_ tiles]] (concat tiles (repeat (- 256 (count tiles)) chr/blank))) pair))))
          (partition 2 (concat tile-banks (repeat (- total wanted) [nil []]))))))

(defn- build-cartridge
  "The cartridge for `program`: NROM, MMC1 or MMC3 (see its :mapper and :fixed)."
  [mapper fixed args]
  (case mapper
    (nil :nrom) (rom/nrom args)
    :mmc1 (mmc1/mmc1 (assoc args :home true
                            :fixed [(mmc1/copy-from-bank :rt/pointer :rt/cursor) fixed]))
    :mmc3 (mmc3/mmc3 (assoc args :fixed [(mmc3/copy-from-bank :rt/pointer :rt/cursor) fixed]))
    (throw (ex-info (str ":mapper is :mmc1, :mmc3 or left out, not " (pr-str mapper)) {:mapper mapper}))))

(defn program
  "Build a game (see the namespace docstring) into a cartridge.

    :name       the ROM's file name
    :states     [[name {:enter forms :update forms :exit forms}] ...];
                all three actions are optional
    :initial    the initial state
    :variables  the game's variables, as for memory/allocate
    :tiles      the graphics, as 16-byte tiles (see cartridj.chr),
                from tile 0. To use `text`, put cartridj.font/tiles first
    :sprite-tiles  optional: tiles for sprites only. Then the background's
                `:tiles` are the first pattern table (256 tiles at most) and
                these the second (256 more), the one sprites are drawn from:
                a sprite's tile number counts from the start of these, and
                the background's from the start of `:tiles`. Without it,
                both use `:tiles`
    :tile-banks [[name tiles] ...]: other sets of 256 tiles for the background, for an
                :mmc1 or :mmc3 cartridge with :sprite-tiles. `(show-tiles name mapper)` puts one in the
                place of `:tiles`. Tiles that every screen needs (the font) should be
                in all of them, with the same numbers
    :palettes   32 colors: four background palettes, then four for sprites
                (see cartridj.palette)
    :screens    {name screen}: backgrounds (see cartridj.screen), drawn
                with (background name) inside draw-screen. One without a
                :solid map takes 256 bytes less, for where nothing asks
                `solid-at`. On an :mmc1 or :mmc3 cartridge, one with a :bank (any name; see
                :bank-tables, which can use the same one) is kept in that bank, all but its :solid map,
                and drawn with (banked-background name)
    :levels     {name level}: levels wider than the screen (see
                cartridj.screen/level), started with (level name) inside
                draw-screen. They need :metatiles too: the map the levels
                were made from. The cartridge is then wired for vertical
                mirroring, so the background can scroll sideways. One with a
                :bank is kept there, and started with `banked-level`
    :tables     {label bytes}: other data to put in the ROM, each under its label
    :songs      {name song}: tunes, started with (play-song name) and stopped with
                (stop-music). Each is in up to four parts (see cartridj.music), or a
                plain list of notes for the triangle channel (see cartridj.sound/song)
    :prg-size   16384 (default) or 32768: how much room the program has
    :bank-tables {bank-name {label bytes}}: tables kept in banks of their own
                rather than with the program, for an :mmc1 cartridge (16 KB
                banks) or an :mmc3 one (8 KB). Each
                is read with `copy-from-bank`: its label is where it is at
                $8000 once the bank is switched in, and its bank's number
                is the symbol :bank/bank-name
    :fixed      code for an :mmc1 or :mmc3 cartridge's last bank, which is always there: routines
                (from a label to an RTS, called with JSR) that switch another bank in with
                `switch-bank` (cartridj.mmc1's or cartridj.mmc3's) to read it where it is, and switch bank 0 back in
                before they return. They run with the NMI off, and can't call subroutines
    :mapper     nil (default: an NROM cartridge, `prg-size` as above) or
                :mmc1: an MMC1 cartridge (see cartridj.mmc1), with the
                program starting at $8000 in the first bank and running on
                into the last: 32 KB, as with :prg-size 32768, but with a
                chip that can switch more banks in. Or :mmc3: an MMC3 cartridge
                (see cartridj.mmc3), with the same 32 KB for the program, smaller
                banks (and more of them), and what a :split needs
    :split      {:line n :x variable}, for an :mmc3 cartridge with :sprite-tiles and :levels:
                while a level is showing, the lines above `line` (a multiple of 8) are scrolled
                to the 16-bit variable `x`, which the game sets, instead of the camera's
                x. At half the camera's x, say, they look further away. There are only 32
                columns of blocks in the PPU, and only the right ones for the camera: so
                the level's rows above the line have to repeat every 32 columns (that's
                checked), and the line should be at the top of a palette's 32-pixel area.
                Line `line` - 1 should be all one color, as it's drawn partly each way
    :tall-levels {name level}: a level taller than the screen (see cartridj.tall, which says how
                to start it). It needs :metatiles too. With :levels as well, the cartridge has to be an
                :mmc3 one, to change the mirroring between them. They can have a :bank too, if they all do,
                and then they're started with `banked-tall-level`
    :controllers 1 (default) or 2: with 2, :pad2/held and :pad2/pressed are the second
                controller's buttons, and see `swap-controllers`
    :overlays   [{:name :doc :draw (fn [variables] shapes)} ...]: things for a
                debugger to draw over the picture, from the game's variables
                (NES.cljs: see nes.inspect.overlay). Passed through as they are

  Returns what rom/nrom returns, with :name."
  [{:keys [name states initial variables tiles sprite-tiles palettes screens levels metatiles tables songs overlays prg-size mapper bank-tables tile-banks fixed split controllers tall-levels]}]
  (let [states (vec states)
        state-names (mapv first states)
        _ (when-not (some #{initial} state-names)
            (throw (ex-info (str ":initial is " (pr-str initial) ", which isn't one of the states " state-names) {})))
        _ (when-not (= 32 (count palettes))
            (throw (ex-info (str ":palettes needs 32 colors, not " (count palettes)) {})))
        state-sub (fn [phase [state-name state]]
                    (sub/sub (keyword (str (clojure.core/name state-name) "-" (clojure.core/name phase)))
                             (get state phase [])))
        ;; (no `and` here: its expansion uses up numbers that label names are made
        ;; from, and the games' prebuilt files in nes-cljs name their labels with them)
        _ (when sprite-tiles
            (when (> (count tiles) 256)
              (throw (ex-info (str "The background's :tiles are " (count tiles) "; with :sprite-tiles there's room for 256") {})))
            (when (> (count sprite-tiles) 256)
              (throw (ex-info (str ":sprite-tiles are " (count sprite-tiles) ": 256 at most") {}))))
        _ (when (seq tile-banks)
            (when-not (contains? #{[:mmc1 true] [:mmc3 true]} [mapper (boolean sprite-tiles)])
              (throw (ex-info ":tile-banks need an :mmc1 or :mmc3 cartridge, and :sprite-tiles" {}))))
        _ (when (seq fixed)
            (when-not (contains? #{:mmc1 :mmc3} mapper)
              (throw (ex-info ":fixed needs an :mmc1 or :mmc3 cartridge" {}))))
        ;; (rows of the table in RAM, if they're in banks)
        tall-rows (when (some :bank (vals tall-levels)) (tall/table-rows tall-levels))
        banked (concat (for [[n s] screens :when (:bank s)]
                         [(:bank s) (keyword "banked-screen" (clojure.core/name n)) (screen/pack (screen/nametable s))])
                       (for [[n l] levels :when (:bank l)]
                         [(:bank l) (keyword "banked-level" (clojure.core/name n)) (concat (:kinds l) (:ids l) (:attributes l))])
                       (for [[n l] tall-levels :when tall-rows]
                         [(:bank l) (keyword "banked-tall-level" (clojure.core/name n)) (tall/banked-bytes tall-rows l)]))
        _ (when (seq banked)
            (when-not (contains? #{:mmc1 :mmc3} mapper)
              (throw (ex-info "Screens and levels with a :bank need an :mmc1 or :mmc3 cartridge" {}))))
        bank-tables (reduce (fn [tables [bank label bytes]]
                              (if (some #(= bank (first %)) tables)
                                (mapv (fn [[n in-bank]] [n (if (= n bank) (concat in-bank [[label bytes]]) in-bank)]) tables)
                                (conj tables [bank [[label bytes]]])))
                            (vec bank-tables)
                            banked)
        ;; (banks are numbered in order, after the program's own first ones)
        bank-number (into {} (map-indexed (fn [i [n _]] [n (+ i (if (= :mmc1 mapper) 1 2))]) bank-tables))
        bank-symbols (fn [what things]
                       (into {} (for [[n t] things :when (:bank t)]
                                  [(keyword what (clojure.core/name n)) (bank-number (:bank t))])))
        in-parts? (music/in-parts? songs)
        levels? (boolean (seq levels))
        tall? (boolean (seq tall-levels))
        _ (when-not (contains? #{nil 1 2} controllers)
            (throw (ex-info (str ":controllers is 1 or 2, not " (pr-str controllers)) {:controllers controllers})))
        _ (when split
            (when-not (= [:mmc3 true true] [mapper (boolean sprite-tiles) levels?])
              (throw (ex-info ":split needs an :mmc3 cartridge, :sprite-tiles and :levels" {})))
            (when-not (contains? (set (range 16 240 8)) (:line split))
              (throw (ex-info (str "A :split's :line is a multiple of 8 from 16 to 232, not " (pr-str (:line split))) {})))
            (doseq [[level-name {:keys [columns ids]}] levels
                    row (range (quot (+ 15 (:line split)) 16))
                    col (range 32 columns)]
              (when-not (= (nth ids (+ row (* 16 col))) (nth ids (+ row (* 16 (- col 32)))))
                (throw (ex-info (str "The level " level-name "'s rows above the :split have to repeat every 32 columns: row "
                                     row " doesn't at column " col)
                                {:level level-name :row row :column col})))))
        _ (when (and tall? levels? (not= :mmc3 mapper))
            (throw (ex-info ":tall-levels and :levels together need an :mmc3 cartridge" {})))
        _ (when (and (or tall? levels?) (not metatiles))
            (throw (ex-info ":levels and :tall-levels need :metatiles too: the map the levels were made from" {})))]
    (assoc (build-cartridge mapper
                            ;; the split's interrupt can come while another bank is switched in
                            [fixed
                             (when (some #(:bank (second %)) screens)
                               (unpack-from-bank (if (= :mmc1 mapper) mmc1/switch-bank mmc3/switch-bank)))
                             (when split (split-irq))]
                            {:code [(reset-code initial)
                                    (when split [[:cli]])
                                    (main-loop (when (some #(:exit (second %)) states)   ; most games have none
                                                 (map #(state-sub :exit %) states))
                                               (map #(state-sub :enter %) states)
                                               (map #(state-sub :update %) states)
                                               (when (seq songs) (if in-parts? music/step music-step))
                                               levels?
                                               (= 2 controllers))
                                    (nmi levels? split tall?)
                                    (when-not split irq)
                                    [:label :palettes]
                                    [:db palettes]
                                    (for [[screen-name s] screens]
                                      [(when-not (:bank s)
                                         [[:label (keyword "screen" (clojure.core/name screen-name))]
                                          [:db (screen/pack (screen/nametable s))]])
                       ;; what's solid, a column at a time (see `solid-at`)
                                       (when (:solid s)
                                         [[:label (keyword "solid" (clojure.core/name screen-name))]
                                          [:db (screen/kind-columns (:solid s))]])])
                                    (when (or levels? tall?)
                                      (let [{:keys [tl tr bl br]} (screen/metatile-tables metatiles)]
                                        [[:label :metatiles/tl] [:db tl]
                                         [:label :metatiles/tr] [:db tr]
                                         [:label :metatiles/bl] [:db bl]
                                         [:label :metatiles/br] [:db br]]))
                                    (for [[level-name l] levels
                                          :when (not (:bank l))
                                          :let [n (clojure.core/name level-name)]]
                                      [[:label (keyword "level-ids" n)] [:db (:ids l)]
                                       [:label (keyword "level-kinds" n)] [:db (:kinds l)]
                                       [:label (keyword "level-attrs" n)] [:db (:attributes l)]])
                                    (when tall? (when-not tall-rows (tall/code tall-levels)))
                                    (for [[label bytes] tables]
                                      [[:label label] [:db bytes]])
                                    (if in-parts?
                                      (music/data songs)
                                      (for [[song-name notes] songs]
                                        [[:label (music/song-label song-name)]
                                         [:db (sound/song notes)]]))]
                             :banks (for [[bank-name in-bank] bank-tables]
                                      [bank-name (for [[label bytes] in-bank]
                                                   [[:label label] [:db bytes]])])
                             :vectors {:nmi :nmi :reset :reset :irq :irq}
                             :symbols (merge hw/registers
                             ;; PPUCTRL: NMI on, and sprites from the second pattern table if they have one
                                             {:ctrl-base (if sprite-tiles 0x88 0x80)}
                                             (bank-symbols "screen-bank" screens)
                                             (bank-symbols "level-bank" levels)
                                             (bank-symbols "tall-bank" tall-levels)
                                             (when tall-rows (tall/ram-symbols tall-rows))
                                             (into {} (for [[n s] screens :when (not (:solid s))]
                                                        [(keyword "solid" (clojure.core/name n)) 0]))
                             ;; the first 8 KB of tiles is banks 0 and 1
                                             (into {} (map-indexed (fn [i [n _]] [(keyword "tiles" (clojure.core/name n)) (+ 2 i)])
                                                                   tile-banks))
                                             (into {} (map-indexed (fn [i n] [(keyword "state" (clojure.core/name n)) i])
                                                                   state-names))
                             ;; each level's last ring start, and how far the camera can go
                                             (into {} (for [[level-name {:keys [columns]}] levels
                                                            :let [n (clojure.core/name level-name)]]
                                                        {(keyword "level-last" n) (- columns 32)
                                                         (keyword "camera-max" n) (* 16 (- columns 16))})))
                             :mirroring (if levels? :vertical :horizontal)
                             :prg-size (if prg-size prg-size 16384)
                             :memory (memory/allocate (concat (runtime-variables state-names)
                                                              (when in-parts? music/variables)
                                                              (when (and (seq songs) (not in-parts?))
                                                                [[:music {:at :u16 :start :u16 :wait :u8 :on :bool}]])
                                                              (when tall? tall/variables)
                                                              (when split
                                                                [[:split {:x :u8 :side :u8}]])
                                                              (when (= 2 controllers)
                                                                [[:pad2 {:held [:bits hw/button-bits] :pressed [:bits hw/button-bits]}]])
                                                              variables))
                             :chr (into (chr/bank (if sprite-tiles
                                                    (into (vec tiles) (concat (repeat (- 256 (count tiles)) chr/blank) sprite-tiles))
                                                    tiles))
                                        (when (seq tile-banks) (tile-bank-bytes tile-banks)))})
           :name name
           :overlays overlays)))
