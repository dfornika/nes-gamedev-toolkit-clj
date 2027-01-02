(ns poco.core
  "The Legend of PoCo: walk round a little world, one screen at a time.

  The D-pad walks (the player faces the way they're going, and their legs
  move while they do); walk off the edge of a screen, through a gap, and you
  arrive in the next one. B swings the stick or the sword (if the player has one). A reads
  a sign (face it first). Start opens the items screen (and closes it
  again); Select goes back to the title. Before the first screen you choose
  who to play as (poco.choose).

  This file is the rules. How things look is in poco.art, and where they
  are in poco.world: that's what to change most. The rest is the machinery
  that makes a program of it, written in cartridj.runtime's terms: states
  (the title, and being in a screen), each with the code to run when it
  starts and every frame.

  At the REPL, `(play! (poco.core/build))` builds the game and runs it:
  change something in any of the three files and run that again."
  (:require [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]
            [cartridj.hardware :as hw]
            [cartridj.mmc1 :as mmc1]
            [cartridj.objects :as objects]
            [cartridj.pictures :as pictures]
            [cartridj.platformer :as platformer]
            [cartridj.runtime :as rt]
            [cartridj.tileset :as tileset]
            [poco.art :as art]
            [poco.blocks :as blocks]
            [poco.cave :as cave]
            [poco.choose :as choose]
            [poco.items :as items]
            [poco.menu :as menu]
            [poco.music :as music]
            [poco.room :as room]
            [poco.sounds :refer [play-sound]]
            [poco.story :as story]
            [poco.talk :as talk]
            [poco.title :as title-screen]
            [poco.world :as world]))

;; ---------------------------------------------------------------------------
;; Numbers to tune

(def pace-speeds
  "How far the player walks each frame, in pixels, as they get going: one
  speed per frame of holding the D-pad, the last being full speed. Letting go,
  they coast back down through the same speeds, in the direction they were
  going, so a stop takes as many frames as the start. Make it shorter, or its
  speeds closer to the last, for less; [1.4] is no inertia at all."
  [0.6 0.9 1.15 1.3 1.4])

(def walk-speed
  "How far the player walks each frame at full speed, in pixels."
  (peek pace-speeds))

(def diagonal-speed
  "How far they walk along each axis when walking diagonally: the speed
  divided by the square root of two (0.7071). Going 1.5 right AND 1.5 down
  is really 2.1 pixels along the diagonal, which is why it felt fast.
  Scaling both by 0.7071 makes the diagonal as long as a straight step."
  (* walk-speed 0.7071))

(def raise-frames
  "How long a swing's first picture (the weapon up: see sprites/player/poses.edn) lasts, in frames."
  2)

(def swing-frames
  "How long a swing of the stick lasts, in frames. The player stands still for all of it."
  6)

(def hold-frames
  "How long the weapon has to be held up, in frames, for letting go of B to swing it again."
  16)

(def swing-reach
  "How far the stick reaches past the player's feet, in pixels: a wimpy
  weapon, so close."
  10)

(def sword-reach
  "How far the wooden sword reaches past the player's feet, in pixels: to the edge of its slash
  (see poco.art/slash-pieces)."
  24)

(def sword-sweep
  "Where the sword hits at each stage of its slash, as it goes round from one side of the player to the
  other: [from to start end]. `from` and `to` are pixels in front of the player's feet, and `start` and `end`
  pixels across them, from 0 at the side it starts from to 1 at the other side: [side pixels further on]."
  [[-6 12 [0 -18] [0 -1]]
   [1 20 [0 -16] [0 1]]
   [1 sword-reach [0 -6] [1 6]]
   [1 20 [1 -1] [1 16]]
   [-6 12 [1 1] [1 18]]])

(def slash-frames-each
  "How long each picture of the sword's slash lasts, in frames. The player stands still for all of them."
  2)

(def sword-frames (+ raise-frames (* art/slash-stages slash-frames-each)))

(defn slash-stage
  "Which of the slash's pictures (1, 2...) it's on with `left` frames of the swing left: 0 while the sword's still going up."
  [left]
  (if (> left (- sword-frames raise-frames)) 0 (- art/slash-stages (quot (dec left) slash-frames-each))))

(def sword-damage
  "How many hits the wooden sword takes off an enemy (the stick takes one)."
  2)

(def hurt-frames
  "How long an enemy flickers after a hit."
  20)

(def start-hearts
  "How many hearts the player starts with (and can have, until someone gives them room for more)."
  3)

(def most-hearts
  "The most they can ever have: how many there's room for in the sprites that are left over."
  5)

(def invincible-frames
  "How long the player flickers, and can't be hurt again, after an enemy
  touches them."
  60)

(def away-seconds
  "About how long a beaten enemy stays away before it's back where it started (if the player isn't
  there to see it), at most 255."
  45)

(def touch-reach
  "How close an enemy's feet have to get to the player's, in pixels, to
  hurt them (they can't overlap: they're stopped at touching)."
  2)

(def enemy-walk-frames
  "How long an enemy walks one way before it thinks again: this many
  frames, plus a random number up to `enemy-walk-spread`. At a pixel a
  frame (a bit slower than the player), 24 to 87 frames is 24 to 87 pixels."
  24)

(def enemy-walk-spread
  "The most frames added to `enemy-walk-frames`, less one: a power of two,
  minus 1 (63 is 64 possible numbers)."
  63)

(def enemy-pause-odds
  "An enemy that's thought again stands still instead of walking one time
  in this many (2 or 4: a half or a quarter of the time). A pause lasts
  as long as a walk."
  4)

(def enemy-walk-every
  "An enemy moves a pixel every this many frames (a power of two: 1 is
  every frame, 2 every other). The player moves `walk-speed` pixels a frame."
  2)

(def enemy-notice-range
  "How close the player has to be, in pixels (along each way), for an
  enemy to notice them: then, when it thinks again, it chases or flees
  (see :when-close in poco.world) instead of wandering."
  56)

(def enemy-alert-frames
  "How long it chases or flees before thinking again: this many frames,
  plus a random number up to `enemy-alert-spread`."
  30)

(def enemy-alert-spread
  "A power of two, minus 1."
  31)

(def boom-frames-each
  "How long each of the explosion's four pictures shows, in frames (a
  power of two: 4 is a quarter of a second for the lot)."
  4)

(def frames-per-step
  "How many frames of each step of the walking, as a power of two (the
  number of times to halve the frame count): 3 is 8 frames, so a step
  takes about an eighth of a second. (That's in the cave: see `stride`.)"
  3)

(def stride
  "How fast the legs go outside the cave, in 32nds of a step a frame: 5 is a step every 6.4 frames."
  5)

(def feet
  "The player is 16x32, but only the feet bump into things: the box from
  the left, top, right and bottom of their picture."
  {:left 3 :top 26 :right 12 :bottom 31})

;; The cave (poco.cave): a side-on level, in pixels, and pixels a frame.

(def cave-physics
  "How running and jumping feel in the cave: Super Mario Bros.' numbers
  (see cartridj.platformer/smb1 for what each is). To tune the feel, change
  some: (merge platformer/smb1 {:run-speed 3 :skid 0.2}). A is jump (hold it for a higher
  one) and B is run."
  platformer/smb1)

(def cave-bounce
  "How fast the player goes up after jumping on a beetle (pixels a frame)."
  3.5)

(def things
  "The coins and beetles in the cave, as a pool of objects (cartridj.objects):
  16 coins and as many beetles as there's room for. :x and :x-hi are where on
  the level (see poco.cave/things for what a place means), :dir which way a
  beetle walks (0 right, 1 left) and which coin a coin is."
  (objects/pool :thing 24 [:coin :beetle] {:x :u8 :x-hi :u8 :y :u8 :dir :u8}))

(def cave-touching
  "How close the player's top left has to be to a thing's place to touch it (see `poco.cave/things`)."
  14)

(def cave-body
  "The player as cartridj.platformer's move-body wants them described: their
  16x32 picture, with the box that bumps into things inside it."
  {:x :cave/x :y :cave/y :vx :cave/vx :vy :cave/vy :wide? true
   :on-ground :cave/on-ground
   :gravity :cave/gravity :max-fall (:max-fall cave-physics)
   :jump-gravity :cave/jump-gravity :fall-gravity :cave/fall-gravity :air-fast :cave/air-fast
   :left 3 :right 12 :top 6 :height 32})

;; ---------------------------------------------------------------------------
;; What the game remembers

(def enemies
  "Every enemy of every screen (:enemies in poco.world), each with its :screen
  and a number (:index): the game keeps how many hits each has left, by
  that number."
  (vec (map-indexed (fn [i enemy] (assoc enemy :index i))
                    (for [[screen {:keys [enemies]}] world/screens
                          enemy enemies]
                      (assoc enemy :screen screen)))))

(defn variables
  "The game's variables (a function, so that there's room for however many `enemies` there are)."
  []
  [[:who      [:enum (zipmap (range) (map :id choose/players))] {:doc "Who the player chose to be (see poco.choose)"}]
   [:screen   [:enum (zipmap (range) world/screen-names)] {:doc "Which screen the player is in"}]
   [:player {:x :u8.8, :y :u8.8}]                      ; fixed point: it can move by parts of a pixel
   [:facing [:enum (zipmap (range) art/directions)] {:doc "The way the player faces"}]
   [:moving :bool {:doc "Walking this frame"}]
   [:speed  :u8.8 {:doc "Pixels to walk this frame: less when going diagonally"}]
   [:walk   :u8   {:doc "Counts frames of walking"}]
   [:pace   :u8   {:doc "How far into getting up to speed the player is (0: stopped, up to the number of `pace-speeds`): it goes up while the D-pad is held and down, coasting, after"}]
   [:drive  :u8   {:doc "The D-pad directions the player is moving in this frame: the ones held, or when none are, the ones they were last going in"}]
   [:drift  :u8   {:doc "The directions held last (what `drive` is while coasting)"}]
   [:slant  :u8   {:doc "Which way the player's walking diagonally: its place in poco.art/slants, from 1 (0: they aren't)"}]
   [:pose   :u8   {:doc "What to draw: 0 standing, 1 to 4 the steps of the walk, 5 and 6 the swing, 7 to 10 the steps of the walk with the weapon held up"}]
   [:winding :u8 {:doc "Frames the weapon's been held up with B, counting to `hold-frames`, when letting go swings it"}]
   [:swing  :u8   {:doc "Frames left of swinging the stick or sword (0: not swinging)"}]
   [:hearts :u8 {:doc "Hearts the player has left (none: the game's over)"}]
   [:heart-room :u8 {:doc "How many hearts the player can have"}]
   [:story [:bits (into {} (map-indexed (fn [i fact] [fact i]) story/facts))] {:doc "What's happened so far: a bit for each of poco.story/facts"}]
   [:invincible :u8 {:doc "Frames left of flickering after being hurt, when nothing can hurt the player"}]
   [:items  [:bits (into {} (map-indexed (fn [i {:keys [id]}] [id i]) items/items))]
    {:doc "The items the player has: a bit each, in the order of poco.items"}]
   [:message :u8 {:doc "Which of poco.talk's messages to show"}]
   [:window :u8 {:doc "Where the top of the text box's window is, in pixels (0: there isn't one)"}]
   [:say-low :u8 {:doc "What the window's place adds to the high byte of its addresses: 0 at the top of the screen, 2 at the bottom"}]
   [:say-at :u8 {:doc "How far through the message its words have been typed"}]
   [:say-line :u8 {:doc "The line of the window that's being typed"}]
   [:say-col :u8 {:doc "How many letters of the line there are so far"}]
   [:say-doing :u8 {:doc "What the window's doing: 0 typing, 1 waiting at the end of a page, 2 waiting at the end, 3 and up wiping the lines"}]
   [:say-fast :bool {:doc "A or B was pressed: the rest of the page is typed at once"}]
   [:enemy-hp [:array (max 1 (count enemies)) :u8] {:doc "Hits each enemy has left (0: gone), as numbered in `enemies`"}]
   [:enemy-hurt [:array (max 1 (count enemies)) :u8] {:doc "Frames each enemy has left of flickering after a hit (it stands stunned meanwhile)"}]
   [:enemy-struck [:array (max 1 (count enemies)) :bool] {:doc "Each enemy that this swing has hit already"}]
   [:enemy-x [:array (max 1 (count enemies)) :u8] {:doc "Where each enemy is: the left of its picture, in pixels"}]
   [:enemy-y [:array (max 1 (count enemies)) :u8] {:doc "Where each enemy is: the top of its picture, in pixels"}]
   [:enemy-dir [:array (max 1 (count enemies)) :u8] {:doc "What each enemy is doing: 0 walking right, 1 left, 2 down, 3 up; 4 standing still; 5 chasing the player; 6 fleeing from them; 7 gone, and has left a coin"}]
   [:enemy-timer [:array (max 1 (count enemies)) :u8] {:doc "Frames until each enemy thinks again; for a beaten one, about how many seconds until it's back"}]
   [:enemy-boom [:array (max 1 (count enemies)) :u8] {:doc "Frames each enemy has left of exploding (it's out of hits, and still being drawn as the explosion)"}]
   [:enemy-face [:array (max 1 (count enemies)) :u8] {:doc "The way each enemy faces, as for :facing"}]
   [:pic-x :u8 {:doc "Where draw-picture draws: the left of the picture"}]
   [:pic-y :u8 {:doc "Where draw-picture draws: the top of the picture"}]
   [:pic-count :u8 {:doc "Bytes of the picture draw-picture is drawing (4 a piece)"}]
   [:way-in :u8 {:doc "On the title, how far the players still have to walk, in pixels"}]
   [:selected :u8 {:doc "The slot the items screen's cursor is on (0 to 7)"}]
   [:redraw :bool {:doc "The words on the items screen need writing"}]
   ;; in the cave the player has a place of their own, on the level (which is wider than a screen)
   [:cave {:x :u16.8, :y :u8.8, :vx :s8.8, :vy :s8.8, :on-ground :bool
           :gravity :s8.8, :jump-gravity :s8.8, :fall-gravity :s8.8, :air-fast :bool}]
   [:cave-feet :u8 {:doc "Where the player's feet were last frame, in the cave (to tell a stomp from a bump)"}]
   [:coin-digits [:array 2 :u8] {:doc "Coins the player has: two decimal digits, tens first"}]
   [:coins-taken [:array 2 :u8] {:doc "A bit for each of the cave's 16 coins: 1 if the player has it"}]
   [:coin-index :u8 {:doc "Counting the cave's coins as they're put out"}]
   (:variable things)
   ;; the screen the player is in, copied out of the bank it's kept in (see `load-screen`)
   [:room [:array room/size :u8] {:doc "The screen's exits, doors, sign, item, people and colors: see poco.room/layout" :hide true}]
   [:screen-blocks [:array blocks/blocks-size :u8] {:doc "The screen's blocks: which block is where (and the words in the text box, while it's drawn)" :hide true}]
   [:screen-attrs [:array blocks/attributes-size :u8] {:doc "The screen's attribute bytes" :hide true}]
   [:screen-solid [:array blocks/solid-size :u8] {:doc "What's solid in the screen (see cartridj.screen/kind-columns)" :hide true}]])

;; ---------------------------------------------------------------------------
;; Code generators

(defn- video-address [addr]
  [[:lda [:imm (bit-shift-right addr 8)]] [:sta :ppuaddr]
   [:lda [:imm (bit-and addr 0xFF)]] [:sta :ppuaddr]])

(defn- palette-set
  "Inside draw-screen: the background palettes and backdrop of a palette set (see
  :palette-sets in tiles.edn): the one that's `at` bytes into the table (an operand)."
  [at]
  (rt/load-colors :palette-sets {:from at :count 16}))

(defn item-palettes
  "Inside draw-screen: the items screen's background palettes."
  []
  (rt/load-colors :item-palettes {:count 16}))

(def ^:private take-away-pickup
  "Inside draw-screen: if the player has already taken the item that's
  lying in this screen (see :pickup in poco.world), draw the floor over it."
  [[:lda (room/at :pickup-bit)]
   [:and :items]
   (gen/when-flag :not-zero
                  (for [[field left] [[:pickup-top 0] [:pickup-bottom 2]]]
                    [[:lda (room/at field 0)] [:sta :ppuaddr]
                     [:lda (room/at field 1)] [:sta :ppuaddr]
                     [:lda (room/at :pickup-on left)] [:sta :ppudata]
                     [:lda (room/at :pickup-on (inc left))] [:sta :ppudata]]))])

(defn- enemies-in
  "The enemies (with their numbers) in the screen called `name`."
  [name]
  (filter #(= name (:screen %)) enemies))

(defn- standing-in
  "The characters (:npcs and enemies) of the screen called `name`."
  [name]
  (concat (:npcs (get (into {} world/screens) name)) (enemies-in name)))

(def ^:private guest-palettes
  "Inside draw-screen: load the sprite palettes of the guest character
  that's in this screen (see asset-tools.sprites): the people and enemies of the
  screen need theirs, in the slots after the shared ones. A screen can have one
  guest's palettes, not two."
  [(for [slot (range (quot room/guest-colors 3))
         :let [color (fn [i] (room/at :guest (+ i (* 3 slot))))]]
     [[:lda (color 0)]
      [:cmp [:imm room/none]]
      (gen/when-flag :not-equal
                     (video-address (+ 0x3F11 (* 4 (+ art/guest-slot slot))))     ; the first of its three colors
                     (for [i (range 3)]
                       [[:lda (color i)] [:sta :ppudata]]))])])

(def ^:private player-palette
  "Inside draw-screen: load the sprite palette of whoever was chosen, and the one after it, which choosing
  borrowed (see poco.choose). Uses A and X."
  [[:lda :who] [:asl :a] [:asl :a] [:tax]
   (video-address (+ 0x3F11 (* 4 art/player-slot)))
   (for [i [1 2 3]]
     [[:lda [:+ :player-colors i] :x] [:sta :ppudata]])
   (video-address (+ 0x3F11 (* 4 (inc art/player-slot))))
   (for [color choose/lasting-colors]
     [[:lda [:imm color]] [:sta :ppudata]])])

(defn- copy-on
  "Inside draw-screen: copy `n` bytes (256 at most) of the screen the player is going into
  to the variable `to`, from where :rt/pointer is, and move that past them."
  [to n]
  [(gen/move16 :rt/cursor [:imm to])
   [:ldy :screen]
   [:lda :room-bank :y]
   [:ldx [:imm (mod n 256)]]
   [:jsr :copy-from-bank]
   (gen/add16 :rt/pointer [:imm n])])

(def ^:private load-screen
  "Inside draw-screen: copy what the cartridge keeps about the screen numbered in :screen
  (see poco.room) out of its bank, which is only switched in meanwhile."
  [[:ldx :screen]
   [:lda :room-lo :x] [:sta :rt/pointer]
   [:lda :room-hi :x] [:sta [:+ :rt/pointer 1]]
   (copy-on :room room/size)
   (copy-on :screen-blocks blocks/blocks-size)
   (copy-on :screen-attrs blocks/attributes-size)
   (copy-on :screen-solid blocks/solid-size)])

(def ^:private screen-background
  "Inside draw-screen: draw the background of the screen, from its blocks
  (see poco.blocks), and make it the screen that `solid-at` asks about.
  It's drawn from the tiles of its area (poco.world/areas)."
  [[:ldx (room/at :area)]
   [:lda :area-tiles :x]
   (call mmc1/select-tiles)
   (video-address 0x2000)
   [:ldx (room/at :area)]
   [:jsr :draw-blocks]
   (gen/move16 :rt/pointer [:imm :screen-attrs])
   (call blocks/draw-attributes)
   ;; (as cartridj.runtime/background does) it doesn't scroll
   (gen/move16 :camera/x [:imm 0])
   (gen/move :scroll/on [:imm 0])
   (gen/move16 :rt/map [:imm :screen-solid])])

(defn show-screen
  "Draw the screen the player is in. The screen goes blank while it does, and
  a blank screen is the backdrop color: so that's black while the screen is
  drawn, and the screen's real backdrop is queued, to be written at the
  vertical blank when the picture comes back (or the screen flashes green
  between screens)."
  []
  (rt/draw-screen
   (video-address 0x3F00)
   [[:lda [:imm 0x0F]] [:sta :ppudata]]
   load-screen
   screen-background
   player-palette
   guest-palettes
   take-away-pickup
   (palette-set (room/at :palettes))
   (video-address 0x3F00)
   [[:lda [:imm 0x0F]] [:sta :ppudata]]       ; (that wrote the backdrop: black again)
   (video-address 0x2000)
   (rt/queue 0x3F00 (room/at :backdrop))))

(def ^:private place-enemy
  (sub/sub
   :place-enemy
   "Enemy X, unhurt and standing where the world says it starts. Changes A."
   [[:lda :enemy-start-hp :x] [:sta :enemy-hp :x]
    [:lda :enemy-start-x :x] [:sta :enemy-x :x]
    [:lda :enemy-start-y :x] [:sta :enemy-y :x]
    [:lda [:imm 0]]
    [:sta :enemy-hurt :x] [:sta :enemy-timer :x] [:sta :enemy-boom :x] [:sta :enemy-face :x]
    [:lda [:imm 4]] [:sta :enemy-dir :x]]))

(def bring-enemies-back
  (sub/sub
   :bring-enemies-back
   "Beaten enemies come back after `away-seconds`, but never in the screen the player's in. Each frame looks
  at one enemy, whichever's number is the last six bits of the frame counter: so each gets its turn every
  64 frames, about a second, and :enemy-timer (which a beaten one isn't using) counts its turns. If its
  coin's still lying there, that goes when it comes back."
   (let [done (asm/genlabel "back")]
     [[:lda :rt/frame] [:and [:imm 63]] [:tax]
      [:cpx :enemy-count]
      [:bcs done]
      [:lda :enemy-hp :x]
      [:bne done]
      [:lda :enemy-timer :x]
      (gen/when-flag :not-zero
                     [:dec :enemy-timer :x]
                     [:rts])
      ;; it's time: is it one of this screen's?
      [:cpx (room/at :enemy-first)]
      (gen/when-flag :carry
                     [:cpx (room/at :enemy-end)]
                     [:bcc done])
      (call place-enemy)
      [:label done]])))

(def place-enemies
  (sub/sub
   :place-enemies
   "Every enemy of every screen, unhurt and standing where the world says it starts."
   (let [more (asm/genlabel "place")
         done (asm/genlabel "placed")]
     [[:ldx [:imm 0]]
      [:label more]
      [:cpx :enemy-count]
      [:beq done]
      (call place-enemy)
      [:inx]
      [:jmp more]
      [:label done]])))

(def start-game
  [(gen/move :screen [:imm (world/screen-number (:screen world/start))])
   (gen/move16 :player/x [:imm (gen/fixed (:x world/start))])
   (gen/move16 :player/y [:imm (gen/fixed (:y world/start))])
   (gen/move :facing [:imm 0])
   (gen/move :moving [:imm 0])
   (gen/move :walk [:imm 0])
   (gen/move :pose [:imm 0])
   (gen/move :swing [:imm 0])
   (gen/move :winding [:imm 0])
   (gen/move :hearts [:imm start-hearts])
   (gen/move :heart-room [:imm start-hearts])
   (gen/move :story [:imm 0])
   (gen/fill :coin-digits 2 [:imm 0])
   (gen/fill :coins-taken 2 [:imm 0])
   (gen/move :invincible [:imm 0])
   (call place-enemies)
   (gen/move :items [:imm menu/starting-bits])
   (gen/move :selected [:imm 0])])

(defn- offset-within
  "Branch to `no` unless `a` minus `b` (one-byte operands: positions on
  the screen) is from `lo` to `hi`."
  [a b lo hi no]
  [(gen/with-operand :lda a) [:sec] (gen/with-operand :sbc b)
   [:clc] [:adc [:imm (bit-and (- lo) 0xFF)]]
   [:cmp [:imm (inc (- hi lo))]] [:bcs no]])

;; The enemies. There can be many, so nothing here is written out for each one: the code is
;; there once, and runs with an enemy's number in X. What's different about each is in tables
;; in the ROM (`enemy-tables`), and what changes is in the variables, an entry each.

(defn- each-enemy
  "Run `body` for every enemy of the screen the player is in, with its number in X
  (and in :rt/slot: after something that changes X, `objects/slot` puts it back). They're
  numbered a screen at a time, so a screen's are the ones from its :enemy-first up to its :enemy-end.
  An enemy that's out of hits is still one of them: see `when-alive`."
  [& body]
  (let [more (asm/genlabel "enemy")
        done (asm/genlabel "enemies-done")]
    [[:ldx (room/at :enemy-first)]
     [:label more]
     [:cpx (room/at :enemy-end)]
     (gen/when-flag :equal [:jmp done])
     [:stx :rt/slot]
     body
     [:ldx :rt/slot]
     [:inx]
     [:jmp more]
     [:label done]]))

(def ^:private left-a-coin
  "What :enemy-dir is for an enemy that's out of hits, and whose coin nobody's picked up."
  7)

(defn- when-its-coin
  "Inside `each-enemy`: run `code` if this one is gone (and has finished exploding), and its coin is
  still lying there."
  [& code]
  [[:lda :enemy-hp :x]
   [:ora :enemy-boom :x]
   (gen/when-flag :zero
                  [:lda :enemy-dir :x]
                  [:cmp [:imm left-a-coin]]
                  (gen/when-flag :equal code))])

(defn- each-npc
  "Run `body` for each of the people (:npcs) of the screen the player is in, with their number in X
  (and in :rt/slot, as for `each-enemy`)."
  [& body]
  (let [more (asm/genlabel "npc")
        done (asm/genlabel "npcs-done")]
    [[:ldx [:imm 0]]
     [:label more]
     [:cpx (room/at :npc-count)]
     (gen/when-flag :equal [:jmp done])
     [:stx :rt/slot]
     body
     [:ldx :rt/slot]
     [:inx]
     [:jmp more]
     [:label done]]))

(defn- when-alive
  "Inside `each-enemy`: run `code` if this one has hits left."
  [& code]
  [[:lda :enemy-hp :x]
   (gen/when-flag :not-zero code)])

(defn- swing-box
  "Where the stick hits when the player faces `direction`: a box just past
  their feet, `swing-reach` deep and as wide as they are (an enemy's feet have to overlap it)."
  [direction]
  (let [{:keys [left top right bottom]} feet
        r swing-reach]
    (case direction
      :right [(inc right) top (+ right r) bottom]
      :left  [(- left r) top (dec left) bottom]
      :down  [left (inc bottom) right (+ bottom r)]
      :up    [left (- top r) right (dec top)])))

(defn slash-box
  "Where the sword hits when the player faces `direction`, at `stage` (1, 2...) of its slash: see `sword-sweep`.
  Like the pictures, it goes round from above to below facing left or right, from left to right
  facing down, and from right to left facing up."
  [direction stage]
  (let [{:keys [left top right bottom]} feet
        [from to start end] (nth sword-sweep (dec stage))
        across (fn [first-side last-side]
                 (sort (for [[side more] [start end]]
                         (if (< first-side last-side)
                           (+ (if (zero? side) first-side last-side) more)
                           (- (if (zero? side) first-side last-side) more)))))
        [x1 x2] (if (= direction :up) (across right left) (across left right))
        [y1 y2] (across top bottom)]
    (case direction
      :right [(+ right from) y1 (+ right to) y2]
      :left  [(- left to) y1 (- left from) y2]
      :down  [x1 (+ bottom from) x2 (+ bottom to)]
      :up    [x1 (- top to) x2 (- top from)])))

(defn- talk-box
  "Where someone the player faces has to be to talk to: the player's feet, and 4 pixels past them."
  [direction]
  (let [{:keys [left top right bottom]} feet
        reach 4]
    (case direction
      :right [left top (+ right reach) bottom]
      :left  [(- left reach) top right bottom]
      :down  [left top right (+ bottom reach)]
      :up    [left (- top reach) right bottom])))

(def ^:private boxes
  "The boxes round the player that an enemy's (or a person's) feet can be in, [left top right bottom] in pixels from the
  top left of their picture: where the stick hits, facing each way (so its box is number :facing), then where the sword does at
  each stage of its slash (see `slash-box-number`), then two more, and
  then the boxes for talking, facing each way. `in-box` and `npc-in-box` take a number."
  (let [{:keys [left top right bottom]} feet]
    (vec (concat (for [direction art/directions] (swing-box direction))
                 (for [direction art/directions, stage (range 1 (inc art/slash-stages))] (slash-box direction stage))
                 [[left top right bottom]
                  [(- left touch-reach) (- top touch-reach) (+ right touch-reach) (+ bottom touch-reach)]]
                 (for [direction art/directions] (talk-box direction))))))

(defn- slash-box-number
  "The number of the box where the sword hits, facing `direction`, at `stage` of its slash."
  [direction stage]
  (+ 4 (* art/slash-stages (.indexOf art/directions direction)) (dec stage)))

(def ^:private feet-box "The number of the box that's the player's feet." (+ 4 (* 4 art/slash-stages)))
(def ^:private near-box "The number of the box that's `touch-reach` round their feet." (inc feet-box))

(def ^:private talk-boxes "The number of the first of the boxes for talking: add :facing." (+ 2 feet-box))

(defn- box-test
  "A subroutine: are the feet of the character in X in box Y (see `boxes`) of the player's? The
  carry flag is clear if they are. Changes A. `xs` and `ys` are where the characters are.

  How far the character is from the player, along each way, has to be from one number to
  another: taking the first away leaves one comparison (what's below it wraps round to a big number)."
  [name who xs ys]
  (sub/sub
   name
   (str "Are the feet of the " who " in X in box Y of the player's? The carry flag is clear if they are.")
   (let [done (asm/genlabel "boxed")]
     [[:lda xs :x] [:sec] (gen/with-operand :sbc (gen/whole :player/x))
      [:clc] [:adc :box-x-add :y] [:cmp :box-x-size :y]
      [:bcs done]
      [:lda ys :x] [:sec] (gen/with-operand :sbc (gen/whole :player/y))
      [:clc] [:adc :box-y-add :y] [:cmp :box-y-size :y]
      [:label done]])))

(def ^:private in-box (box-test :in-box "enemy" :enemy-x :enemy-y))
(def ^:private npc-in-box (box-test :npc-in-box "person" (room/at :npc-x) (room/at :npc-y)))

(def feet-in-way
  (sub/sub
   :feet-in-way
   "A is 1 if the player's feet are in something solid, or in a character
  standing in the screen, and 0 if the way is clear."
   (let [hit (asm/genlabel "bumped")
         done (asm/genlabel "free")
         {:keys [left top right bottom]} feet]
     [(for [[dx dy] [[left top] [right top] [left bottom] [right bottom]]]
        [(rt/probe (gen/whole :player/x) dx (gen/whole :player/y) dy)
         (rt/on-kinds [:solid :sign] [[:jmp hit]])])
      (each-npc
       [:ldy [:imm feet-box]]
       (call npc-in-box)
       (gen/when-flag :no-carry [:jmp hit]))
      (each-enemy
       (when-alive
        [:ldy [:imm feet-box]]
        (call in-box)
        (gen/when-flag :no-carry [:jmp hit])))
      [:lda [:imm 0]]
      [:jmp done]
      [:label hit]
      [:lda [:imm 1]]
      [:label done]])))

(defn- leave-screen
  "The player's gone past the `edge` of the screen (:left :right :up :down):
  into the screen on that side, if there is one, and otherwise back to where
  they were (`put-back`). Arriving puts them just inside the opposite edge."
  [edge put-back]
  (let [arrive ({:left  #(gen/move16 :player/x [:imm (gen/fixed 222)])
                 :right #(gen/move16 :player/x [:imm (gen/fixed 2)])
                 :up    #(gen/move16 :player/y [:imm (gen/fixed 200)])
                 :down  #(gen/move16 :player/y [:imm (gen/fixed 2)])} edge)]
    [[:lda (room/at :exits (.indexOf room/edges edge))]
     [:cmp [:imm room/none]]
     (gen/if-flag :equal
                  put-back
                  [[:sta :screen]
                   (arrive)
                   (rt/restart)])]))             ; start the new screen afresh

(defn- corner-solid
  "Run `then` if the corner [dx dy] of the player's feet is in something solid."
  [[dx dy] then]
  [(rt/probe (gen/whole :player/x) dx (gen/whole :player/y) dy)
   (rt/on-kinds [:solid :sign] then)])

(defn- slide-round
  "Inside `step`, when the player has walked into something: put them back
  (`revert`) and, if only one of the two corners of the feet at the front
  is in a wall, nudge them a pixel across (away from the wall), so they
  slide round the corner instead of sticking to it. Walking into the
  middle of a wall, or into a person, only puts them back."
  [axis sign revert]
  (let [horizontal? (= axis :player/x)
        {:keys [left top right bottom]} feet
        front (if horizontal?
                (if (= sign :+) right left)
                (if (= sign :+) bottom top))
        [first-corner second-corner] (if horizontal?
                                       [[front top] [front bottom]]
                                       [[left front] [right front]])
        across (gen/whole (if horizontal? :player/y :player/x))
        nudge (fn [more?]
                [(gen/with-operand (if more? :inc :dec) across)
                 (call feet-in-way)
                 (gen/when-flag :not-zero
                                (gen/with-operand (if more? :dec :inc) across))])
        first-blocked (asm/genlabel "corner")
        done (asm/genlabel "slid")]
    [(corner-solid first-corner [[:jmp first-blocked]])
     ;; the first corner is clear: if the second isn't, nudge towards the first
     (corner-solid second-corner [revert (nudge false) [:jmp done]])
     revert
     [:jmp done]
     [:label first-blocked]
     (corner-solid second-corner [revert [:jmp done]])
     revert
     (nudge true)
     [:label done]]))

(defn- drive-in
  "Run `body` if the player is moving in the direction of `button` this frame
  (see :drive)."
  [button & body]
  [[:lda :drive]
   [:and [:imm (hw/buttons button)]]
   (gen/when-flag :not-zero body)])

(defn- step
  "What walking in a direction does. `axis` is :player/x or :player/y,
  `sign` which way it changes, and the player crosses `edge` when the whole pixels of `axis` are
  `edge-at` or more (walking past 0 wraps round to 255, so that's how
  walking off the left or top shows up) but less than `edge-until`, if
  that's given (going off the top, the player has to get their feet
  into the top row of the screen first, or any column would be a way out)."
  [button {:keys [axis sign edge edge-at edge-until]}]
  (let [done (asm/genlabel "stepped")
        revert (gen/move16 axis :rt/old)
        leave [(leave-screen edge revert) [:jmp done]]]
    (drive-in button
              [(gen/move :moving [:imm 1])
               (gen/move16 :rt/old axis)                       ; where we were
               ((if (= sign :+) gen/add16 gen/sub16) axis :speed)
               [:lda (gen/whole axis)]
               [:cmp [:imm edge-at]]
               (gen/when-flag :carry
                              (if edge-until
                                [[:cmp [:imm edge-until]]
                                     ;; (only if the feet are clear of the wall there)
                                 (gen/when-flag :no-carry
                                                (call feet-in-way)
                                                (gen/when-flag :zero leave))]
                                leave))
               (call feet-in-way)
               (gen/when-flag :not-zero (slide-round axis sign revert))
               [:label done]])))

(def enter-door
  (sub/sub
   :enter-door
   "If the player's feet are in a door, go through it: into the screen it
  leads to (see :door and :doors in poco.world), at the place it says."
   [(rt/probe (gen/whole :player/x) (quot (+ (:left feet) (:right feet)) 2)
              (gen/whole :player/y) (:top feet))
    (rt/on-kinds
     [:door]
     ;; after the probe, :rt/px is the x of the block the feet are in, and Y its row
     (let [next-door (asm/genlabel "door")
           this-one (asm/genlabel "thisdoor")
           done (asm/genlabel "doored")]
       [[:tya] (repeat 4 [:asl :a]) [:sta :rt/temp]
        [:lda :rt/px] (repeat 4 [:lsr :a]) [:ora :rt/temp] [:sta :rt/temp]
        [:ldx [:imm 0]]
        [:label next-door]
        [:lda (room/at :door-to) :x]
        [:cmp [:imm room/none]]
        (gen/when-flag :equal [:jmp done])
        [:lda (room/at :door-at) :x]
        [:cmp [:imm room/anywhere]]
        [:beq this-one]
        [:cmp :rt/temp]
        [:beq this-one]
        [:inx]
        [:cpx [:imm room/most-doors]]
        [:bne next-door]
        [:jmp done]
        [:label this-one]
        (gen/move :pace [:imm 0])   ; stopped: through a door, they arrive standing
        (play-sound :door)
        [:lda (room/at :door-to) :x]
        [:cmp [:imm room/to-cave]]
        (gen/if-flag
         :equal
         (rt/transition :cave)
         [[:sta :screen]
          [:lda [:imm 0]] [:sta (gen/lo :player/x)] [:sta (gen/lo :player/y)]
          [:lda (room/at :door-x) :x] [:sta (gen/hi :player/x)]
          [:lda (room/at :door-y) :x] [:sta (gen/hi :player/y)]
          [:lda (room/at :door-facing) :x] [:sta :facing]
          (rt/restart)])
        [:label done]]))]))

(def pick-up
  (sub/sub
   :pick-up
   "If the player's feet are on an item lying about, take it: it's theirs
  (a bit of `items`), the game says so, and when that's read the screen is
  drawn again without it. An item
  that's been taken is still there as far as the map goes, so it only
  counts the first time."
   [(rt/probe (gen/whole :player/x) (quot (+ (:left feet) (:right feet)) 2)
              (gen/whole :player/y) (quot (+ (:top feet) (:bottom feet)) 2))
    (rt/on-kinds
     [:pickup]
     [[:lda (room/at :pickup-bit)]
      [:and :items]
      [:cmp (room/at :pickup-bit)]           ; (the same if they have it, or if nothing's here)
      (gen/when-flag :not-equal
                     [:lda :items]
                     [:ora (room/at :pickup-bit)]
                     [:sta :items]
                     (play-sound :item)
                     (gen/move :message (room/at :pickup-message))
                     (rt/transition :talk))])]))

(def buy
  (sub/sub
   :buy
   "The player has pressed A at the thing for sale that's number X of the screen's :wares (see
  poco.world): it's theirs, if they have the coins and don't have one already, and the
  game says which. The price comes off the two digits of :coin-digits."
   (let [ones [:+ :coin-digits 1]
         pay (asm/genlabel "pay")
         done (asm/genlabel "bought")
         say (fn [sound message] [(play-sound sound) message [:sta :message] (rt/transition :talk)])]
     [[:lda (room/at :ware-bit) :x]
      [:and :items]
      (gen/when-flag :not-zero
                     (say :no [:lda [:imm (talk/number [:have-one])]])
                     [:jmp done])
      ;; ten coins or more is enough for anything
      [:lda :coin-digits]
      [:bne pay]
      [:lda ones]
      [:cmp (room/at :ware-price) :x]
      [:bcs pay]
      (say :no [:lda (room/at :ware-dear) :x])
      [:jmp done]
      [:label pay]
      [:lda ones]
      [:sec]
      [:sbc (room/at :ware-price) :x]
      (gen/when-flag :no-carry           ; below zero: take one of the tens
                     [:dec :coin-digits]
                     [:clc] [:adc [:imm 10]])
      [:sta ones]
      [:lda :items]
      [:ora (room/at :ware-bit) :x]
      [:sta :items]
      (say :item [:lda (room/at :ware-sold) :x])
      [:label done]])))

(def ^:private at-sign
  (sub/sub
   :at-sign
   "The player has pressed A at a sign, or something else to face, and `probe` has just looked at
  it: :rt/px is its x, and Y the row of its block. If it's for sale (one of the screen's :wares) they
  buy it, and if not the game says what's on the screen's :sign."
   (let [more (asm/genlabel "ware")
         no-ware (asm/genlabel "noware")
         done (asm/genlabel "signed")]
     [[:tya] (repeat 4 [:asl :a]) [:sta :rt/temp]
      [:lda :rt/px] (repeat 4 [:lsr :a]) [:ora :rt/temp] [:sta :rt/temp]
      [:ldx [:imm 0]]
      [:label more]
      [:lda (room/at :ware-at) :x]
      [:cmp [:imm room/none]]
      [:beq no-ware]
      [:cmp :rt/temp]
      (gen/when-flag :equal (call buy) [:jmp done])
      [:inx]
      [:cpx [:imm room/most-wares]]
      [:bne more]
      [:label no-ware]
      [:lda (room/at :sign)]
      [:cmp [:imm room/none]]
      (gen/when-flag :not-equal
                     [:sta :message]
                     (rt/transition :talk))
      [:label done]])))

(def read-sign
  (sub/sub
   :read-sign
   "A reads a sign: if the player faces one, close enough, the game says
  what it says (the :sign of the screen, in poco.world), or sells it to them (its :wares)."
   (let [done (asm/genlabel "read")
         {:keys [left right top bottom]} feet
         middle (quot (+ left right) 2)
         ahead {:down [middle (+ bottom 4)] :up [middle (- top 4)]
                :left [(- left 4) (quot (+ top bottom) 2)] :right [(+ right 4) (quot (+ top bottom) 2)]}]
     (rt/when-pressed
      :a
      [(for [[i direction] (map-indexed vector art/directions)
             :let [[dx dy] (ahead direction)]]
         [[:lda :facing]
          [:cmp [:imm i]]
          (gen/when-flag :equal
                         (rt/probe (gen/whole :player/x) dx (gen/whole :player/y) dy)
                         (rt/on-kinds
                          [:sign]
                          (call at-sign))
                         [:jmp done])])
       [:label done]]))))

(def ^:private dpad
  (bit-or (hw/buttons :left) (hw/buttons :right) (hw/buttons :up) (hw/buttons :down)))

(def ^:private face-the-way
  "Inside `move-player`, when they're moving: face that way. Going diagonally, they go on facing whichever of the
  two ways they already were, and with the weapon held up they don't turn at all. Changes A and X."
  (let [done (asm/genlabel "facing")]
    [[:lda :winding]
     [:bne done]
     [:ldx :facing]
     [:lda :facing-buttons :x]
     [:and :drive]
     [:bne done]
     ;; (left or right first, if it's two at once)
     (for [direction [:right :left :down :up]]
       [[:lda :drive]
        [:and [:imm (hw/buttons direction)]]
        (gen/when-flag :not-zero
                       (gen/move :facing [:imm (.indexOf art/directions direction)])
                       [:jmp done])])
     [:label done]]))

(def ^:private keep-in-step
  "Inside `move-player`, going diagonally: make the parts of a pixel of x and y match, so that the two always
  move on by a pixel in the same frame. (Otherwise they take turns, and the player goes in little stairs.) Going
  right and up, or left and down, one grows as the other shrinks, so it's what's left of the pixel."
  [[:lda (gen/lo :player/x)]
   [:ldx :slant]
   (let [opposite (asm/genlabel "opposite")
         done (asm/genlabel "instep")]
     [[:cpx [:imm (inc (.indexOf art/slants :down-left))]]
      [:beq opposite]
      [:cpx [:imm (inc (.indexOf art/slants :up-right))]]
      [:bne done]
      [:label opposite]
      [:eor [:imm 0xFF]]
      [:label done]])
   [:sta (gen/lo :player/y)]])

(def move-player
  (sub/sub
   :move-player
   "Walk with the D-pad: a step in each direction held, then put back
  anything that's gone into something solid. x and y are done separately,
  so the player slides along a wall."
   [(gen/move :moving [:imm 0])
    (gen/move :slant [:imm 0])
    [:lda :swing]
    (gen/when-flag
     :zero
     ;; which way: the D-pad, or when it's let go, the way they were going, until they stop
     [:lda :pad/held]
     [:and [:imm dpad]]
     (gen/if-flag
      :not-zero
      [[:sta :drive]
       [:sta :drift]
       [:lda :pace]
       [:cmp [:imm (count pace-speeds)]]
       (gen/when-flag :no-carry [:inc :pace])]
      [[:lda :pace]
       (gen/if-flag :zero
                    (gen/move :drive [:imm 0])
                    [[:dec :pace]
                     (gen/move :drive :drift)])])
     ;; the speed for this far into getting up to speed (pace 1 is the first), and
     ;; the slower speed for going diagonally (a left or right and an up or down)
     [:lda :drive]
     (gen/when-flag
      :not-zero
      [:ldx :pace]
      [:lda :pace-lo :x] [:sta (gen/lo :speed)]
      [:lda :pace-hi :x] [:sta (gen/hi :speed)]
      [:ldy :drive]
      [:lda :slant-of :y]
      [:sta :slant]
      (gen/when-flag :not-zero
                     [:lda :pace-diag-lo :x] [:sta (gen/lo :speed)]
                     [:lda :pace-diag-hi :x] [:sta (gen/hi :speed)]
                     keep-in-step)
      face-the-way)
     (step :right {:axis :player/x :sign :+ :edge :right :edge-at 240})
     (step :left  {:axis :player/x :sign :- :edge :left  :edge-at 240})
     (step :down  {:axis :player/y :sign :+ :edge :down  :edge-at 208})
     (step :up    {:axis :player/y :sign :- :edge :up    :edge-at 224 :edge-until 246})
    ;; the walk: standing still is pose 0, and walking goes round pose 1 to 4
     [:lda :moving]
     (gen/if-flag :not-zero
                  [[:lda :walk] [:clc] [:adc [:imm stride]] [:sta :walk]
                   (repeat 5 [:lsr :a])
                   [:and [:imm 3]]
                   [:clc] [:adc [:imm 1]]
                   [:sta :pose]]
                  [(gen/move :walk [:imm 0])
                   (gen/move :pose [:imm 0])]))]))

(def strike
  (sub/sub
   :strike
   "The weapon's in box :rt/temp (see `boxes`): every enemy in the screen whose feet are in it, and that
  this swing hasn't hit yet, loses as many hits as the box takes (the stick's one, the sword's
  `sword-damage`), and flickers for a moment, or explodes if it has none left."
   [(each-enemy
     (when-alive
      [:lda :enemy-struck :x]
      (gen/when-flag
       :zero
       [:ldy :rt/temp]
       (call in-box)
       (gen/when-flag
        :no-carry
        [:inc :enemy-struck :x]
        [:lda :enemy-hp :x] [:sec] [:sbc :box-damage :y]
        ;; (not below zero)
        (gen/when-flag :no-carry [:lda [:imm 0]])
        [:sta :enemy-hp :x]
        [:lda [:imm hurt-frames]] [:sta :enemy-hurt :x]
        (play-sound :hit)
        ;; out of hits: it explodes
        [:lda :enemy-hp :x]
        (gen/when-flag :zero
                       [:sta :enemy-hurt :x]
                       (play-sound :boom)
                       [:lda [:imm left-a-coin]] [:sta :enemy-dir :x]
                       [:lda [:imm away-seconds]] [:sta :enemy-timer :x]
                       [:lda [:imm (* 4 boom-frames-each)]] [:sta :enemy-boom :x])))))]))

(def gain-coin
  (sub/sub
   :gain-coin
   "The player has one more coin, up to 99 (two digits is all the counter has). Changes A."
   [(play-sound :coin)
    [:lda :coin-digits]
    [:cmp [:imm 9]]
    (gen/when-flag :equal
                   [:cmp [:+ :coin-digits 1]]
                   (gen/when-flag :equal [:rts]))
    (gen/inc-decimal :coin-digits 2)]))

(def take-coins
  (sub/sub
   :take-coins
   "The player picks up the coin that a beaten enemy left, if their feet are touching where it stood."
   (each-enemy
    (when-its-coin
     [:ldy [:imm near-box]]
     (call in-box)
     (gen/when-flag :no-carry
                    [:lda [:imm 4]] [:sta :enemy-dir :x]     ; (it's gone, and so is the coin)
                    (call gain-coin))))))

(defn- lose-heart
  "The player loses a heart, and flickers. Sets the zero flag if that was the last. Changes A."
  []
  [(play-sound :hurt)
   (gen/move :invincible [:imm invincible-frames])
   [:dec :hearts]
   (gen/when-flag :zero (play-sound :over))
   [:lda :hearts]])

(def hurt-player
  (sub/sub
   :hurt-player
   "An enemy in the screen that's touching the player (and isn't stunned)
  takes a heart off them, and then they flicker for `invincible-frames`,
  when nothing can hurt them. Out of hearts, the game's over: back to the
  title."
   (let [done (asm/genlabel "unhurt")]
     [[:lda :invincible]
      (gen/when-flag :not-zero
                     [:dec :invincible]
                     [:jmp done])
      (each-enemy
       (when-alive
        [:lda :enemy-hurt :x]
        (gen/when-flag
         :zero
         [:ldy [:imm near-box]]
         (call in-box)
         (gen/when-flag :no-carry
                        (lose-heart)
                        (gen/when-flag :zero (rt/transition :title))
                        [:jmp done]))))
      [:label done]])))

(def draw-hearts
  (sub/sub
   :draw-hearts
   "The player's hearts, in the black bar at the top of the screen: a full one for
  each they have, and an outline for each they've lost."
   (let [full (tileset/tile art/sprite-tiles :heart)
         empty (tileset/tile art/sprite-tiles :heart-empty)
         p (:palette art/heart-look)
         done (asm/genlabel "hearts")
         oam (fn [field] [:+ :oam field])]
     [[:ldx :rt/oam-next]
      (for [i (range most-hearts)]
        [[:lda :heart-room]
         [:cmp [:imm (inc i)]]
         (gen/when-flag :no-carry [:jmp done])
         [:lda [:imm 7]] [:sta (oam 0) :x]
         [:lda :hearts]
         [:cmp [:imm (inc i)]]
         (gen/if-flag :carry [:lda [:imm full]] [:lda [:imm empty]])
         [:sta (oam 1) :x]
         [:lda [:imm p]] [:sta (oam 2) :x]
         [:lda [:imm (+ 8 (* 10 i))]] [:sta (oam 3) :x]
         [:inx] [:inx] [:inx] [:inx]])
      [:label done]
      [:stx :rt/oam-next]])))

(def draw-coin-counter
  (sub/sub
   :draw-coin-counter
   "The coin counter, in the black bar at the top right: a coin and two digits."
   (let [digit (fn [i] [[:lda [:+ :coin-digits i]] [:clc] [:adc [:imm (tileset/tile art/sprite-tiles :digits)]]])]
     (rt/sprite-text 208 7 [(tileset/tile art/sprite-tiles :coin-icon) (digit 0) (digit 1)] art/coin-slot))))

(defn- has-sword
  "Sets the zero flag if the player hasn't got the sword. Changes A."
  []
  [[:lda :items] [:and [:imm (menu/item-bit :sword)]]])

(def sword-strikes
  (sub/sub
   :sword-strikes
   "The sword hits whoever's where it has got to, in this frame of its swing."
   [[:lda :facing] (repeat 4 [:asl :a]) [:ora :swing] [:tax]
    [:lda :slash-boxes :x] [:sta :rt/temp]
    (call strike)]))

(def start-swing
  (sub/sub
   :start-swing
   "The player swings the sword, or the stick if they haven't got it: they stand still, and it hits from
  the first frame. The stick hits once, in front of them, and the sword all the way round (see `swing-stick`)."
   [(gen/move :winding [:imm 0])
    (gen/move :walk [:imm 0])
    (gen/move :pace [:imm 0])
    (gen/move :pose [:imm 5])
    (each-enemy [:lda [:imm 0]] [:sta :enemy-struck :x])
    (has-sword)
    (gen/if-flag :not-zero
                 [(gen/move :swing [:imm sword-frames])
                  (play-sound :slash)
                  (call sword-strikes)]
                 [(gen/move :swing [:imm swing-frames])
                  (play-sound :swing)
                  (gen/move :rt/temp :facing)
                  (call strike)])]))

(def swing-stick
  (sub/sub
   :swing-stick
   "B swings the stick or sword, if the player has one, as soon as it's pressed: the weapon goes up
  (pose 5) for `raise-frames`, then comes down (pose 6), the sword all the way round in its slash (see
  `draw-slash`), hitting as it goes. If B's still held after that, the weapon is held up, over the
  walk's legs if they walk (poses 5 and 7 to 10), and letting go after `hold-frames` or more swings it
  again. Run after `move-player`, which sets the walking pose."
   (let [done (asm/genlabel "swung")]
     [[:lda :swing]
      (gen/when-flag
       :not-zero
       [:dec :swing]
       (gen/when-flag :zero
                      (gen/move :pose [:imm 0])
                      [:jmp done])
       (gen/move :pose [:imm 6])
       (has-sword)
       (gen/if-flag :not-zero
                    [[:lda :swing]
                     [:cmp [:imm (inc (- sword-frames raise-frames))]]
                     (gen/when-flag :carry (gen/move :pose [:imm 5]))
                     (call sword-strikes)]
                    [[:lda :swing]
                     [:cmp [:imm (inc (- swing-frames raise-frames))]]
                     (gen/when-flag :carry (gen/move :pose [:imm 5]))])
       [:jmp done])
      [:lda :items]
      [:and [:imm (bit-or (menu/item-bit :stick) (menu/item-bit :sword))]]
      (gen/when-flag :zero [:jmp done])
      (rt/when-pressed :b (call start-swing) [:jmp done])
      [:lda :pad/held]
      [:and [:imm (hw/buttons :b)]]
      (gen/if-flag
       :not-zero
       [[:lda :winding]
        [:cmp [:imm hold-frames]]
        (gen/when-flag :no-carry [:inc :winding])
        ;; standing: pose 5; walking: pose 1 to 4, which is 7 to 10 raised
        [:lda :pose]
        (gen/if-flag :zero
                     (gen/move :pose [:imm 5])
                     [[:clc] [:adc [:imm 6]] [:sta :pose]])]
       [[:ldx :winding]
        (gen/move :winding [:imm 0])
        [:cpx [:imm hold-frames]]
        (gen/when-flag :carry (call start-swing))])
      [:label done]])))

(def ^:private enemy-blocked
  (sub/sub
   :enemy-blocked
   "A is 1 (and the zero flag clear) if the feet of the enemy in X are in something solid
  or in the player's, and 0 if not. Changes Y."
   (let [{:keys [left top right bottom]} feet
         blocked (asm/genlabel "blocked")
         done (asm/genlabel "looked")]
     [(for [[dx dy] [[left top] [right top] [left bottom] [right bottom]]]
        [(rt/probe (gen/indexed :enemy-x :x) dx (gen/indexed :enemy-y :x) dy)
         (rt/on-kinds [:solid :sign] [[:jmp blocked]])])
      [:ldy [:imm feet-box]]
      (call in-box)
      (gen/when-flag :no-carry [:jmp blocked])
      [:lda [:imm 0]]
      [:jmp done]
      [:label blocked]
      [:lda [:imm 1]]
      [:label done]])))

(defn- enemy-walk
  "A subroutine: the enemy in X turns to face `direction` and takes a pixel's step
  that way, along `axis` (:enemy-x or :enemy-y), `more?` (right or down) or not. It goes
  back if that's off the screen, in something solid, or into the player."
  [direction axis more?]
  (sub/sub
   (keyword (str "enemy-walk-" (name direction)))
   (str "The enemy in X turns " (name direction) " and takes a step, if nothing's in the way.")
   (let [back (asm/genlabel "back")
         done (asm/genlabel "moved")]
     [[:lda [:imm (.indexOf art/directions direction)]]
      [:sta :enemy-face :x]
      [(if more? :inc :dec) axis :x]
      [:lda axis :x]
      [:cmp [:imm (if (= axis :enemy-x) 224 208)]]   ; (walking off 0 wraps round to 255)
      [:bcs back]
      (call enemy-blocked)
      [:beq done]
      [:label back]
      [(if more? :dec :inc) axis :x]
      [:label done]])))

(def ^:private enemy-walks
  "The four ways to walk, in the order that :enemy-dir numbers them."
  [(enemy-walk :right :enemy-x true)
   (enemy-walk :left :enemy-x false)
   (enemy-walk :down :enemy-y true)
   (enemy-walk :up :enemy-y false)])

(defn- toward-player
  "Inside `move-enemies`: a step along `axis` (:enemy-x or :enemy-y) towards
  the player, or (`away?`) away from them: nothing if it's level with them."
  [axis away?]
  (let [[right left down up] enemy-walks
        [more less] (if (= axis :enemy-x) [right left] [down up])
        done (asm/genlabel "level")]
    [[:lda axis :x]
     (gen/with-operand :cmp (gen/whole (if (= axis :enemy-x) :player/x :player/y)))
     (gen/when-flag :equal [:jmp done])
     ;; carry: it's past the player (bigger)
     (gen/if-flag :carry
                  (call (if away? more less))
                  (call (if away? less more)))
     [:label done]]))

(def ^:private enemy-think
  (sub/sub
   :enemy-think
   "The enemy in X decides what to do next (:enemy-dir), and for how long: if the player is close
  (`enemy-notice-range`) it chases or flees (its :when-close), and if not
  it picks a way to walk, or to stand, at random."
   (let [far (asm/genlabel "far")
         done (asm/genlabel "thought")
         r enemy-notice-range
         pause-mask (* (dec enemy-pause-odds) 0x40)]
     [(offset-within (gen/indexed :enemy-x :x) (gen/whole :player/x) (- r) r far)
      (offset-within (gen/indexed :enemy-y :x) (gen/whole :player/y) (- r) r far)
      ;; close: chase (5) or flee (6), or (0 in the table) either
      [:lda :enemy-when-close :x]
      (gen/when-flag :zero
                     (call rt/random) [:and [:imm 1]] [:clc] [:adc [:imm 5]])
      [:sta :enemy-dir :x]
      (call rt/random)
      [:and [:imm enemy-alert-spread]]
      [:clc] [:adc [:imm enemy-alert-frames]]
      [:sta :enemy-timer :x]
      [:jmp done]
      [:label far]
      ;; far: a pause, or a way to walk
      (call rt/random)
      [:and [:imm pause-mask]]
      [:cmp [:imm pause-mask]]
      (gen/if-flag :equal
                   [:lda [:imm 4]]
                   [(call rt/random) [:and [:imm 3]]])
      [:sta :enemy-dir :x]
      (call rt/random)
      [:and [:imm enemy-walk-spread]]
      [:clc] [:adc [:imm enemy-walk-frames]]
      [:sta :enemy-timer :x]
      [:label done]])))

(def move-enemies
  (sub/sub
   :move-enemies
   "What each enemy of the screen does this frame. If it's not stunned, it's doing
  something (`enemy-dir`): walking a way, standing, chasing the player or fleeing from
  them, a pixel at a time, until its timer runs out. Then it thinks again: see `enemy-think`."
   (let [next-one (asm/genlabel "enemy-moved")]
     (each-enemy
      (when-alive
       [:lda :enemy-hurt :x]
       (gen/when-flag :not-zero [:jmp next-one])
       [:lda :enemy-timer :x]
       (gen/if-flag :zero (call enemy-think) [:dec :enemy-timer :x])
       (when (> enemy-walk-every 1)
         [[:lda :rt/frame] [:and [:imm (dec enemy-walk-every)]]
          (gen/when-flag :not-zero [:jmp next-one])])
       ;; 0 to 3 are ways to walk, 4 is standing still
       (for [[i walk] (map-indexed vector enemy-walks)]
         [[:lda :enemy-dir :x]
          [:cmp [:imm i]]
          (gen/when-flag :equal (call walk) [:jmp next-one])])
       (for [[i away?] [[5 false] [6 true]]]
         [[:lda :enemy-dir :x]
          [:cmp [:imm i]]
          (gen/when-flag :equal
                         (toward-player :enemy-x away?)
                         (toward-player :enemy-y away?)
                         [:jmp next-one])]))
      [:label next-one]))))

(def draw-picture
  (sub/sub
   :draw-picture
   "Draw the picture whose number is in A (see poco.art/all-pictures), with
  its top left at :pic-x, :pic-y."
   [[:tay]
    (pictures/draw :picture {:x :pic-x :y :pic-y :count :pic-count})]))

(defn- draw
  "Draw `pieces` (one of poco.art/all-pictures) with its top left at x, y
  (one-byte operands)."
  [x y pieces]
  [(gen/with-operand :lda x) [:sta :pic-x]
   (gen/with-operand :lda y) [:sta :pic-y]
   [:lda [:imm (art/picture-number pieces)]]
   (call draw-picture)])

(def ^:private window-top-row "The window's first row of tiles, when it's at the top of the screen." 4)
(def ^:private window-lower "How many rows further down it is at the bottom: 16, so only the address's high byte differs." 16)
(def ^:private window-height "Rows of tiles, with the frame." 8)

(def ^:private covered
  (sub/sub
   :covered
   "Is any of the 32 rows of pixels from :pic-y under the text box's window? The carry flag is clear if so. (Sprites
  are drawn in front of the background, so someone who's there has to be left out.) Changes A."
   [[:lda :window]
    [:cmp [:imm 1]]
    [:lda [:imm 0xFF]]
    (gen/when-flag :carry
                   [:lda :pic-y] [:clc] [:adc [:imm 31]] [:sec] [:sbc :window])
    [:cmp [:imm (+ 31 (* 8 window-height))]]]))

(def ^:private draw-enemies
  (sub/sub
   :draw-enemies
   "Draw the enemies of the screen: not the ones that are out of hits (but they explode first), and
  one that's just been hit flickers. One that's walking takes steps. One that's gone may have left a coin."
   (let [unseen (asm/genlabel "unseen")
         halvings (count (take-while #(< % boom-frames-each) (iterate #(* 2 %) 1)))]
     (each-enemy
      (gen/move :pic-x (gen/indexed :enemy-x :x))
      (gen/move :pic-y (gen/indexed :enemy-y :x))
      (call covered)
      (gen/when-flag :no-carry [:jmp unseen])
      ;; exploding: the next of the four pictures, over the middle of where it
      ;; was (a 16x16 picture on a 16x32 body)
      [:lda :enemy-boom :x]
      (gen/when-flag :not-zero
                     [:dec :enemy-boom :x]
                     (gen/add :pic-y [:imm 8])
                     [:lda :enemy-boom :x]
                     (repeat halvings [:lsr :a])
                     [:tay]
                     [:lda :boom-pictures :y]
                     (call draw-picture)
                     [:jmp unseen])
      (when-alive
       [:lda :enemy-hurt :x]
       (gen/when-flag :not-zero
                      [:dec :enemy-hurt :x]
                      [:lda :enemy-hurt :x]
                      [:and [:imm 2]]
                      (gen/when-flag :not-zero [:jmp unseen]))
       ;; its picture is number kind * 16 + face * 4 + step in :enemy-pictures: step 0
       ;; is standing still, and 1 and 2 the walk's
       [:lda :enemy-face :x] [:asl :a] [:asl :a]
       [:ora :enemy-kind :x]
       [:sta :rt/temp]
       [:lda :enemy-dir :x]
       [:cmp [:imm 4]]
       (gen/when-flag :not-equal
                      [:lda :window]     ; (they stand still while someone's talking)
                      (gen/when-flag :zero
                                     [:inc :rt/temp]
                                     [:lda :rt/frame] [:and [:imm 8]]
                                     (gen/when-flag :not-zero [:inc :rt/temp])))
       [:ldy :rt/temp]
       [:lda :enemy-pictures :y]
       (call draw-picture)
       [:jmp unseen])
      ;; (where its feet were)
      (when-its-coin
       (rt/metasprite :pic-x :pic-y
                      (mapv (fn [[tile x y attributes]] [tile (+ x 4) (+ y 16) attributes])
                            (tileset/sprites art/sprite-tiles :coin art/coin-slot))))
      [:label unseen]))))

(def draw-characters
  (sub/sub
   :draw-characters
   "Draw the people of the screen (:npcs in poco.world), who stand where it puts them, and its enemies."
   [(each-npc
     (gen/move :pic-x (gen/indexed (room/at :npc-x) :x))
     (gen/move :pic-y (gen/indexed (room/at :npc-y) :x))
     (call covered)
     (gen/when-flag :carry
                    [:lda (room/at :npc-picture) :x]
                    (call draw-picture)))
    (call draw-enemies)]))

(def ^:private most-sprites
  "The most sprites a screen's enemies and people can take: the NES draws 64, and the player (8), the
  sword's slash, the hearts and the coin counter (3) need theirs."
  (- 64 most-hearts 3 8 (apply max (for [direction art/directions, stage (range 1 (inc art/slash-stages))]
                                     (count (art/slash-pieces direction stage))))))

(defn- enemy-tables
  "What the code for enemies (see `each-enemy`) reads: how each starts out, how it behaves, its pictures; and the player's `boxes`."
  []
  (let [kinds (vec (distinct (map :kind enemies)))
        a-byte #(bit-and % 0xFF)
        ;; (a table can't be empty)
        per-enemy (fn [f] (if (seq enemies) (mapv f enemies) [0]))
        place (zipmap world/screen-names (range))]
    (when-not (apply <= 0 (map (comp place :screen) enemies))
      (throw (ex-info "`enemies` has to be in the order of the screens: a screen's are next to each other" {})))
    (when (> (count kinds) 16)
      (throw (ex-info (str "There are " (count kinds) " kinds of enemy, and room for 16") {})))
    (doseq [name world/screen-names :let [n (reduce + (map #(count (art/character-pieces (:kind %))) (standing-in name)))] :when (> n most-sprites)]
      (throw (ex-info (str "The screen " (pr-str name) "'s people and enemies take " n " sprites: there are only " most-sprites) {})))
    {:enemy-count [(count enemies)]
     :enemy-start-hp (per-enemy :hp)
     :enemy-start-x (per-enemy :x)
     :enemy-start-y (per-enemy :y)
     :enemy-when-close (per-enemy (fn [{:keys [when-close]}] ({:either 0, :chase 5, :flee 6} (or when-close :either))))
     :enemy-kind (per-enemy (fn [{:keys [kind]}] (* 16 (.indexOf kinds kind))))
     :enemy-pictures (if (seq kinds)
                       (vec (for [kind kinds, direction art/directions, step (range 4)]
                              (art/picture-number (if (art/walks? kind)
                                                    (art/character-pieces kind step direction)
                                                    (art/character-pieces kind)))))
                       [0])
     ;; counting down: the last of the explosion's pictures first
     :boom-pictures (vec (for [n [4 3 2 1]] (art/picture-number (art/pieces (keyword (str "explosion-0" n)) false))))
     ;; an enemy's feet overlap a box if it's from (box's left - feet's right) to (box's right - feet's left) away
     :box-x-add (mapv (fn [[x1 _ _ _]] (a-byte (- (:right feet) x1))) boxes)
     :box-x-size (mapv (fn [[x1 _ x2 _]] (inc (- (- x2 (:left feet)) (- x1 (:right feet))))) boxes)
     :box-y-add (mapv (fn [[_ y1 _ _]] (a-byte (- (:bottom feet) y1))) boxes)
     :box-y-size (mapv (fn [[_ y1 _ y2]] (inc (- (- y2 (:top feet)) (- y1 (:bottom feet))))) boxes)
     :box-damage (into (vec (repeat 4 1)) (repeat (* 4 art/slash-stages) sword-damage))}))

(def talk-to
  (sub/sub
   :talk-to
   "A talks to someone: if the player faces a character that has something
  to say (the :says or :talks of an :npc in poco.world), close enough, the game says
  it: the first of their talks that fits (see poco.story), and what comes of it happens."
   (let [done (asm/genlabel "talked")
         more (asm/genlabel "talk")
         next-one (asm/genlabel "nexttalk")
         ;; go on to the next talk unless `have` has all of the bits in `table`
         needs (fn [table have] [[:lda have] [:and table :x] [:cmp table :x] [:bne next-one]])]
     (rt/when-pressed
      :a
      (each-npc
       [:lda :facing] [:clc] [:adc [:imm talk-boxes]] [:tay]
       (call npc-in-box)
       (gen/when-flag
        :no-carry
        [:lda (room/at :npc-says) :x]
        [:cmp [:imm room/none]]
        (gen/when-flag :not-equal
                       [:tax]
                       [:label more]
                       (needs :talk-has :items)
                       (needs :talk-done :story)
                       [:lda :story] [:and :talk-not :x]
                       (gen/when-flag :not-zero
                                      [:label next-one]
                                      [:inx]             ; (the last one always fits)
                                      [:jmp more])
                       [:lda :talk-message :x] [:sta :message]
                       [:lda :items] [:and :talk-keeps :x] [:sta :items]
                       [:lda :story] [:ora :talk-does :x] [:sta :story]
                       [:lda :talk-heart :x]
                       (gen/when-flag :not-zero
                                      [:lda :heart-room]
                                      [:cmp [:imm most-hearts]]
                                      (gen/when-flag :no-carry [:inc :heart-room])
                                      (gen/move :hearts :heart-room)
                                      (play-sound :item))
                       (rt/transition :talk)
                       [:jmp done])))
      [:label done]))))

(def draw-player
  (sub/sub
   :draw-player
   "Draw the picture for the way the player faces and the step they're on:
  the table :player-pictures has the picture's number (see poco.art), by
  facing * 32 + pose. If the pose has a weapon in it, and they have the sword, it's that one.
  Walking diagonally has pictures of its own, in the same table."
   [(gen/with-operand :lda (gen/whole :player/x)) [:sta :pic-x]
    (gen/with-operand :lda (gen/whole :player/y)) [:sta :pic-y]
    [:lda :facing]
    (repeat 5 [:asl :a])
    [:ora :pose]
    [:tax]
    [:lda :pose]
    [:cmp [:imm art/first-swing]]
    (gen/when-flag :carry
                   (has-sword)
                   (gen/when-flag :not-zero
                                  [:txa] [:clc] [:adc [:imm art/sword-steps]] [:tax]))
    ;; (taking a step, 1 to 4, and not with the weapon up)
    (let [straight (asm/genlabel "straight")]
      [[:lda :slant]
       [:beq straight]
       [:lda :pose]
       [:beq straight]
       [:cmp [:imm art/first-swing]]
       [:bcs straight]
       [:ldy :slant]
       [:dey]
       [:tya]
       (repeat 5 [:asl :a])
       [:ora :pose]
       [:ora [:imm art/slant-steps]]
       [:tax]
       [:label straight]])
    [:lda :player-pictures :x]
    (call draw-picture)]))

(def draw-slash
  (sub/sub
   :draw-slash
   "While the sword's swinging: the sword, sweeping round in front of the player, over anyone who's
  there. Like `draw-picture`, but it can go off the side of the screen: x is worked out in two bytes, and a
  piece that isn't on the screen is left out (or it would come in at the other side)."
   (let [done (asm/genlabel "slashed")]
     [[:lda :swing]
      [:beq done]
      [:cmp [:imm (inc (- sword-frames raise-frames))]]      ; (it's still going up)
      [:bcs done]
      (has-sword)
      [:beq done]
      [:ldx :facing]
      (gen/with-operand :lda (gen/whole :player/y)) [:clc] [:adc :slash-y :x] [:sta :pic-y]
      (gen/with-operand :lda (gen/whole :player/x)) [:clc] [:adc :slash-x :x] [:sta :pic-x]
      [:lda :slash-x-hi :x] [:adc [:imm 0]] [:sta :rt/temp]
      [:txa] (repeat 4 [:asl :a]) [:ora :swing] [:tax]
      [:ldy :slash-pictures :x]
      (pictures/draw :picture {:x (gen/pair :pic-x :rt/temp) :y :pic-y :count :pic-count})
      [:label done]])))

(def draw-player-unless-flickering
  (sub/sub
   :draw-player-unless-flickering
   "Draw the player, but not every other few frames while they're
  flickering after being hurt."
   [[:lda :invincible]
    [:and [:imm 4]]
    (gen/when-flag :zero (call draw-player))]))

;; ---------------------------------------------------------------------------
;; The items screen

(def draw-icons
  "Inside draw-screen: over the empty frame of each slot whose item the
  player has, that item's picture (two rows of two tiles)."
  (for [[i {:keys [id]}] (map-indexed vector items/items)
        :let [[c r] (menu/slot-block i)
              [top-left top-right bottom-left bottom-right]
              (tileset/block art/tiles (keyword "item" (name id)))]]
    [[:lda :items]
     [:and [:imm (menu/bit-of i)]]
     (gen/when-flag :not-zero
                    (rt/at (* 2 c) (* 2 r))
                    [:lda [:imm top-left]] [:sta :ppudata]
                    [:lda [:imm top-right]] [:sta :ppudata]
                    (rt/at (* 2 c) (inc (* 2 r)))
                    [:lda [:imm bottom-left]] [:sta :ppudata]
                    [:lda [:imm bottom-right]] [:sta :ppudata])]))

(defn- queue-line
  "Queue a line of words for the background, from the bytes :rt/pointer
  points to (from `offset`), written at `row`. X is the queue's end."
  [row offset]
  (let [address (rt/tile-address menu/text-column row)]
    [[:lda [:imm (bit-shift-right address 8)]] [:sta :video-queue :x] [:inx]
     [:lda [:imm (bit-and address 0xFF)]]      [:sta :video-queue :x] [:inx]
     [:lda [:imm menu/text-columns]]           [:sta :video-queue :x] [:inx]
     [:ldy [:imm offset]]
     (gen/do-while :not-equal
                   [:lda [:ind :rt/pointer] :y]
                   [:sta :video-queue :x]
                   [:inx]
                   [:iny]
                   [:cpy [:imm (+ offset menu/text-columns)]])]))

(def show-item-text
  (sub/sub
   :show-item-text
   "Write what the selected slot's item is called, and what it says, to
  the background (at the next vertical blank). Each slot's words are 64
  bytes in a table, so slot s is at s * 64: the high byte is s / 4, and
  the low byte (s mod 4) * 64. A slot whose item the player doesn't have
  says ?????"
   [[:ldx :selected]
    [:lda :bit-of :x]
    [:and :items]
    (gen/if-flag :not-zero
                 [[:lda :selected] [:lsr :a] [:lsr :a] [:sta :rt/temp]
                  [:lda :selected] [:and [:imm 3]]
                  (repeat 6 [:asl :a])
                  [:clc] [:adc [:imm [:lo :item-text]]] [:sta :rt/pointer]
                  [:lda :rt/temp] [:adc [:imm [:hi :item-text]]] [:sta [:+ :rt/pointer 1]]]
                 (gen/move16 :rt/pointer [:imm :item-unknown]))
    [:ldx :rt/queue-end]
    (queue-line menu/name-row 0)
    (queue-line menu/doc-row 32)
    [:stx :rt/queue-end]]))

(def move-cursor
  (sub/sub
   :move-cursor
   "The D-pad moves the cursor round the eight slots (two rows of four),
  wrapping round at the sides. Up and down both swap the rows."
   [(rt/when-pressed :right
                     [[:lda :selected] [:and [:imm 3]] [:cmp [:imm 3]]
                      (gen/if-flag :equal
                                   [[:lda :selected] [:sec] [:sbc [:imm 3]]]
                                   [[:lda :selected] [:clc] [:adc [:imm 1]]])
                      [:sta :selected]
                      (play-sound :cursor)
                      (gen/move :redraw [:imm 1])])
    (rt/when-pressed :left
                     [[:lda :selected] [:and [:imm 3]]
                      (gen/if-flag :zero
                                   [[:lda :selected] [:clc] [:adc [:imm 3]]]
                                   [[:lda :selected] [:sec] [:sbc [:imm 1]]])
                      [:sta :selected]
                      (play-sound :cursor)
                      (gen/move :redraw [:imm 1])])
    (for [button [:up :down]]
      (rt/when-pressed button
                       [[:lda :selected] [:eor [:imm 4]] [:sta :selected]
                        (play-sound :cursor)
                        (gen/move :redraw [:imm 1])]))]))

(def draw-cursor
  (sub/sub
   :draw-cursor
   "A box round the selected slot, drawn as four corners, and blinking."
   (let [tile (tileset/tile art/sprite-tiles :cursor)
         p (:palette art/cursor-look)]
     [[:lda :rt/frame]
      [:and [:imm 16]]
      (gen/when-flag :zero
                     [:ldx :selected]
                     [:lda :slot-x :x] [:sta :rt/temp]
                     [:lda :slot-y :x] [:sta :rt/temp2]
                     (rt/metasprite :rt/temp :rt/temp2
                                    [[tile 0 0 p]
                                     [tile 8 0 (bit-or p 0x40)]
                                     [tile 0 8 (bit-or p 0x80)]
                                     [tile 8 8 (bit-or p 0xC0)]]))])))

(def eat
  (sub/sub
   :eat
   "A eats what the cursor is on, if it's something to eat (:hearts in items.edn), the player has
  it, and they've lost a heart: they get hearts back and the item's gone. Then
  the items screen is drawn afresh, without it."
   (for [[i {:keys [id hearts]}] (map-indexed vector items/items)
         :when hearts]
     [[:lda :selected]
      [:cmp [:imm i]]
      (gen/when-flag
       :equal
       [:lda :items]
       [:and [:imm (menu/item-bit id)]]
       (gen/when-flag
        :not-zero
        [:lda :hearts]
        [:cmp :heart-room]
        (gen/when-flag
         :no-carry
         [:clc] [:adc [:imm hearts]]
         [:cmp :heart-room]
         (gen/when-flag :carry [:lda :heart-room])    ; (no more than they can have)
         [:sta :hearts]
         (play-sound :eat)
         [:lda :items]
         [:and [:imm (bit-xor 0xFF (menu/item-bit id))]]
         [:sta :items]
         (rt/restart))))])))

;; ---------------------------------------------------------------------------
;; The text box

(defn- window-tile [piece] (+ (tileset/tile art/tiles :window) (art/window-pieces piece)))
(def ^:private space (tileset/tile art/tiles :box-font))

(defn- window-address
  "The address of a tile of the window (at the top of the screen; `:say-low` more in the high byte at the bottom)."
  [col row]
  (rt/tile-address (+ 2 col) (+ window-top-row row)))

(def ^:private line-addresses
  "Where each line of words starts: every other row."
  (mapv #(window-address 2 (+ 2 (* 2 %))) (range talk/lines)))

(defn- draw-window
  "Inside draw-screen: the window's frame, empty, and its colors. The top of the frame is
  at the start of :screen-blocks."
  []
  (let [go-to-row (fn [row]
                    (let [address (window-address 0 row)]
                      [[:lda [:imm (bit-shift-right address 8)]] [:clc] [:adc :say-low] [:sta :ppuaddr]
                       [:lda [:imm (bit-and address 0xFF)]] [:sta :ppuaddr]]))
        put (fn [tile] [[:lda [:imm tile]] [:sta :ppudata]])
        across (fn [tile]
                 [[:lda [:imm tile]]
                  [:ldx [:imm (- talk/frame-width 2)]]
                  (gen/do-while :not-equal [:sta :ppudata] [:dex])])]
    [(go-to-row 0)
     [:ldx [:imm 0]]
     (gen/do-while :not-equal
                   [:lda :screen-blocks :x] [:sta :ppudata]
                   [:inx]
                   [:cpx [:imm talk/frame-width]])
     (for [row (range 1 (dec window-height))]
       [(go-to-row row) (put (window-tile :down)) (across space) (put (window-tile :down))])
     (go-to-row (dec window-height))
     (put (window-tile :bottom-left)) (across (window-tile :across)) (put (window-tile :bottom-right))
     ;; the last palette, in the two rows of attribute bytes it covers. It starts and ends in the middle
     ;; of a byte: the other half is the screen's, as :screen-attrs has it
     (for [row [0 1]
           :let [first-byte (* 8 (+ row (quot window-top-row 4)))
                 at-end (fn [i ours]
                          [[:lda [:+ :screen-attrs i] :x] [:ora [:imm ours]] [:sta :ppudata]])]]
       [[:lda :say-low] (repeat 4 [:asl :a]) [:tax]              ; 32 bytes further on at the bottom
        [:lda [:imm 0x23]] [:sta :ppuaddr]
        [:txa] [:clc] [:adc [:imm (+ 0xC0 first-byte)]] [:sta :ppuaddr]
        (at-end first-byte 0xCC)
        [:lda [:imm 0xFF]]
        (repeat 6 [:sta :ppudata])
        (at-end (+ first-byte 7) 0x33)])]))

(def box-enter
  "Open the window over the screen, empty: at the bottom, or at the top if that's where the
  player is, or who they're talking to. Message number `message` is
  copied out of its bank to :screen-blocks (the screen
  is loaded again after the window)."
  [[:lda (gen/whole :player/y)]
   [:ldx :facing]                        ; 0 is down: whoever they're talking to is lower still
   (gen/when-flag :zero [:clc] [:adc [:imm 24]])
   [:ldx [:imm 0]]
   [:ldy [:imm (* 8 window-top-row)]]
   [:cmp [:imm (- (* 8 (+ window-top-row window-lower)) 32)]]
   (gen/when-flag :no-carry
                  [:ldx [:imm (quot window-lower 8)]]
                  [:ldy [:imm (* 8 (+ window-top-row window-lower))]])
   [:stx :say-low]
   [:sty :window]
   (gen/move :say-at [:imm talk/frame-width])
   (for [v [:say-line :say-col :say-doing :say-fast]] (gen/move v [:imm 0]))
   (rt/draw-screen
    [[:ldx :message]
     [:lda :message-lo :x] [:sta :rt/pointer]
     [:lda :message-hi :x] [:sta [:+ :rt/pointer 1]]
     (gen/move16 :rt/cursor [:imm :screen-blocks])
     [:ldx [:imm talk/most]]
     [:lda [:imm :bank/messages]]
     [:jsr :copy-from-bank]
     (draw-window)])])

(defn- to-queue
  "Put bytes in the video queue (X is where it's up to): each of `loads` is an instruction that leaves one in A."
  [& loads]
  (for [load loads] [load [:sta :video-queue :x] [:inx]]))

(defn- queue-in-window
  "Queue one tile (an operand) at a place in the window."
  [col row tile]
  (let [address (window-address col row)]
    [[:ldx :rt/queue-end]
     (to-queue [[:lda [:imm (bit-shift-right address 8)]] [:clc] [:adc :say-low]]
               [:lda [:imm (bit-and address 0xFF)]]
               [:lda [:imm 1]]
               [:lda tile])
     [:stx :rt/queue-end]]))

(def ^:private type-letter
  (sub/sub
   :type-letter
   "The next letter of the message goes in the window. At the end of a page, or of the
  message, :say-doing says so instead."
   [[:ldy :say-at]
    [:lda :screen-blocks :y]
    [:inc :say-at]
    [:cmp [:imm talk/new-line]]
    (gen/when-flag :equal
                   [:inc :say-line]
                   (gen/move :say-col [:imm 0])
                   [:rts])
    (gen/when-flag :carry              ; new-page is 1 more than new-line, and the-end 2
                   [:sec] [:sbc [:imm talk/new-line]]
                   [:sta :say-doing]
                   [:rts])
    [:sta :rt/temp]
    [:ldy :say-line]
    [:ldx :rt/queue-end]
    (to-queue [[:lda :line-hi :y] [:clc] [:adc :say-low]]
              [[:lda :line-lo :y] [:clc] [:adc :say-col]]
              [:lda [:imm 1]]
              [:lda :rt/temp])
    [:stx :rt/queue-end]
    [:inc :say-col]
    ;; every other letter ticks (but not a space, nor when they're hurried along)
    [:lda :say-at] [:and [:imm 1]] [:ora :say-fast]
    (gen/when-flag :zero
                   [:lda :rt/temp] [:cmp [:imm space]]
                   (gen/when-flag :not-equal (play-sound :letter)))]))

(def say
  (sub/sub
   :say
   "The words of the window, a frame's worth. :say-doing is 0 while they're being typed (a letter
  every other frame, or eight a frame once A or B is pressed), 1 at the end of a page and 2 at the end of it
  all (the arrow blinks, waiting for A or B), and from 3 the lines being wiped for the next page."
   (let [typing (asm/genlabel "typing")
         waiting (asm/genlabel "waiting")
         done (asm/genlabel "said")
         arrow [(- talk/frame-width 4) (dec window-height)]
         on-a-or-b (fn [& code] [[:lda :pad/pressed] [:and [:imm (bit-or (hw/buttons :a) (hw/buttons :b))]] (gen/when-flag :not-zero code)])]
     [[:lda :say-doing]
      (gen/when-flag :zero [:jmp typing])
      [:cmp [:imm 3]]
      (gen/when-flag :no-carry [:jmp waiting])
      ;; wiping: the last line first. After the first, there's a page to type
      [:tay] [:dey] [:dey] [:dey]
      [:ldx :rt/queue-end]
      (to-queue [[:lda :line-hi :y] [:clc] [:adc :say-low]]
                [:lda :line-lo :y]
                [:lda [:imm talk/width]])
      [:ldy [:imm talk/width]]
      [:lda [:imm space]]
      (gen/do-while :not-equal [:sta :video-queue :x] [:inx] [:dey])
      [:stx :rt/queue-end]
      [:dec :say-doing]
      [:lda :say-doing]
      [:cmp [:imm 2]]
      (gen/when-flag :equal
                     (for [v [:say-doing :say-line :say-col :say-fast]] (gen/move v [:imm 0])))
      [:jmp done]

      [:label waiting]
      [:ldy [:imm (window-tile :across)]]
      [:lda :rt/frame] [:and [:imm 16]]
      (gen/when-flag :not-zero [:ldy [:imm (window-tile :arrow)]])
      [:sty :rt/temp]
      (queue-in-window (first arrow) (second arrow) :rt/temp)
      (on-a-or-b
       (queue-in-window (first arrow) (second arrow) [:imm (window-tile :across)])
       [:lda :say-doing]
       [:cmp [:imm 2]]
       (gen/when-flag :equal (rt/transition :screen) [:jmp done])
       (gen/move :say-doing [:imm (+ 2 talk/lines)])
       [:jmp done])
      [:jmp done]

      [:label typing]
      (on-a-or-b (gen/move :say-fast [:imm 1]))
      [:lda :say-fast]
      (gen/when-flag :zero
                     [:lda :rt/frame] [:and [:imm 1]]
                     (gen/when-flag :not-zero (call type-letter))
                     [:jmp done])
      (for [_ (range 8)] [[:lda :say-doing] (gen/when-flag :zero (call type-letter))])
      [:label done]])))

;; ---------------------------------------------------------------------------
;; States

(def title
  "The title (poco.title): the players walk in from the right and stop, facing us, the letters gleam, and
  PRESS START blinks. Start can be pressed at any time."
  {:enter  [(rt/draw-screen (rt/show-tiles :title-picture)
                            (rt/load-colors :title-colors)
                            (rt/banked-background :title))
            (gen/move :way-in [:imm title-screen/way-in])
            (gen/move :rt/mask [:imm 0x1A])]     ; no sprites in the 8 pixels at the left: see title-screen/last-x
   :exit   [(gen/move :rt/mask [:imm 0x1E])]
   :update [(for [[slot x] (map-indexed vector title-screen/player-xs)
                  :let [waiting (asm/genlabel "waiting")]]
              ;; they're `way-in` pixels to the right of where they'll stop
              [[:lda [:imm x]] [:clc] [:adc :way-in]
               (gen/when-flag :carry [:jmp waiting])
               [:cmp [:imm (inc title-screen/last-x)]]
               (gen/when-flag :carry [:jmp waiting])
               [:sta :pic-x]
               (gen/move :pic-y [:imm title-screen/player-y])
               [:ldx [:imm (* 5 slot)]]
               [:lda :way-in]
               (gen/when-flag :not-zero
                              ;; a step every 8 pixels, and not all on the same foot
                              [:lsr :a] [:lsr :a] [:lsr :a] [:clc] [:adc [:imm slot]] [:and [:imm 3]]
                              [:sec] [:adc [:imm (* 5 slot)]] [:tax])
               [:lda :title-pictures :x]
               (call draw-picture)
               [:label waiting]])
            [:lda :way-in]
            (gen/when-flag :not-zero [:dec :way-in])
            [:lda :rt/frame] [:lsr :a] [:lsr :a] [:tay]
            (rt/queue 0x3F01 [[:lda :title-gleam :y]])
            (for [[frame tiles] [[0 title-screen/with-words] [44 title-screen/without-words]]]
              [[:lda :rt/frame] [:and [:imm 63]] [:cmp [:imm frame]]
               (gen/when-flag :equal
                              (apply rt/queue (apply rt/tile-address title-screen/words-at) (map (fn [tile] [:imm tile]) tiles)))])
            (rt/when-pressed :start
                             [(rt/stir-random)
                              (play-sound :item)
                              (rt/transition :choose)])]})

(def choose-player
  "Choosing who to play as (poco.choose). Left and right move the arrow, round and round, Start or A
  starts the game, and B goes back to the title. The arrow starts on whoever was played last."
  (let [step (fn [button by]
               (rt/when-pressed button
                                [[:lda :who] [:clc] [:adc [:imm by]] [:and [:imm 3]] [:sta :who]
                                 (play-sound :cursor)]))]
    {:enter  [(rt/draw-screen
               (rt/show-tiles nil)
               (palette-set [:imm (room/palettes-at :stage)])
               (video-address 0x3F10)
               [:ldx [:imm 0]]
               (gen/do-while :not-equal
                             [:lda :player-colors :x] [:sta :ppudata]
                             [:inx] [:cpx [:imm 16]])
               (rt/background :choose))]
     :update [(step :right 1)
              (step :left 3)
              (for [[slot x] (map-indexed vector choose/player-xs)]
                (draw [:imm x] [:imm choose/player-y] (art/player-in-palette slot)))
              ;; the arrow, a pixel or two up and down
              [:ldx :who]
              [:lda :choose-x :x] [:sta :rt/temp]
              [:lda :rt/frame] [:lsr :a] [:lsr :a] [:lsr :a] [:and [:imm 3]] [:tax]
              [:lda :choose-bob :x] [:clc] [:adc [:imm choose/arrow-y]] [:sta :rt/temp2]
              (rt/metasprite :rt/temp :rt/temp2 choose/arrow)
              [:lda :pad/pressed] [:and [:imm (bit-or (hw/buttons :start) (hw/buttons :a))]]
              (gen/when-flag :not-zero
                             (rt/stir-random) start-game (play-sound :item) (rt/transition :screen))
              (rt/when-pressed :b (rt/transition :title))]}))

(defn- unless-leaving
  "Run `body` unless something this frame has already asked to go somewhere else: through
  a door, off the edge, into the text box. The place it's for isn't there until the next frame."
  [& body]
  [[:lda :rt/state]
   [:cmp :rt/next]
   (gen/when-flag :equal body)])

(def screen
  "Being in a screen. Arriving draws it, and `restart` (walking into
  another screen) arrives afresh."
  {:enter  [(gen/move :winding [:imm 0])
            (gen/move :window [:imm 0])
            (show-screen)]
   :update [(call move-player)
            (call swing-stick)
            (unless-leaving (call enter-door))
            (unless-leaving
             (call pick-up)
             (call read-sign)
             (call talk-to)
             (call move-enemies)
             (call hurt-player)
             (call take-coins)
             (call bring-enemies-back))
            (call draw-slash)
            (call draw-player-unless-flickering)
            (call draw-characters)
            (call draw-hearts)
            (call draw-coin-counter)
            (rt/when-pressed :start (rt/transition :items))
            (rt/when-pressed :select (rt/transition :title))]})

;; ---------------------------------------------------------------------------
;; The cave

(defn- cave-palettes
  "Inside draw-screen: the cave's background palettes and backdrop."
  []
  (palette-set [:imm (room/palettes-at :cave)]))

(defn- shifted
  "`pieces` (see rt/metasprite) moved `dx` right and `dy` down."
  [pieces dx dy]
  (mapv (fn [[tile x y attributes]] [tile (+ x dx) (+ y dy) attributes]) pieces))

(def beetle-palette
  "The sprite palette the cave's beetles use: the guests' slot, which the cave has no guests for."
  art/guest-slot)

(let [x16 (objects/field16 things :x)
      field #(objects/field things %)]

  (def take-coin
    (sub/sub
     :take-coin
     "The coin in slot X has been touched: it's the player's. A coin is a bit of
  :coins-taken, so it stays taken when the cave starts again."
     [;; (its number is in :dir)
      (gen/with-operand :lda (field :dir))
      (repeat 3 [:lsr :a])
      [:tay]
      (gen/with-operand :lda (field :dir))
      [:and [:imm 7]]
      [:tax]
      [:lda :bit-of :x]
      [:ora :coins-taken :y]
      [:sta :coins-taken :y]
      (objects/slot)
      (objects/remove-it things)
      (call gain-coin)]))

  (def walk-beetle
    (sub/sub
     :walk-beetle
     "The beetle in slot X takes a step, a pixel every other frame, and turns
  round at a wall or at the edge of what it's walking on."
     [[:lda :rt/frame]
      [:and [:imm 1]]
      (gen/when-flag :zero
        ;; (its picture is drawn 12 below its y: its middle's at 16, and what it's on at 24)
        (platformer/walk {:x x16 :y (field :y) :dir (field :dir) :right 17 :wall 16 :floor 24}))]))

  (def hurt-by-beetle
    (sub/sub
     :hurt-by-beetle
     "A beetle has touched the player (not from above): a heart gone, unless
  they're still flickering from the last one; and at none, game over."
     [[:lda :invincible]
      (gen/when-flag :zero
                     (lose-heart)
                     (gen/when-flag :zero (rt/transition :title)))]))

  (def update-cave-things
    (sub/sub
     :update-cave-things
     "Every coin and beetle: the beetles walk, and anything the player touches
  happens: a coin is picked up; a beetle is squashed if the player was above
  it a moment ago (they bounce), and hurts them if not."
     (let [player-x (gen/whole16 :cave/x)
           player-y (gen/whole :cave/y)]
       [(objects/each
         things
         (objects/by-type things {:beetle [(call walk-beetle)]})
         (objects/by-type
          things
          {:coin [(gen/when-close [player-x player-y] [x16 (field :y)] cave-touching
                                  (call take-coin))]
           :beetle
           [;; across, then down: their feet below the beetle's top (its place's y and 12),
            ;; and their head above its bottom (14)
            (gen/when-close [player-x [:imm 0]] [x16 [:imm 0]] 12
                            (gen/with-operand :lda (field :y)) [:clc] [:adc [:imm 12]] [:sta :rt/temp]
                            [:lda player-y] [:clc] [:adc [:imm 32]] [:sta :rt/temp2]
                            [:lda :rt/temp] [:cmp :rt/temp2]
                            (gen/when-flag
                             :no-carry
                             (gen/with-operand :lda (field :y)) [:clc] [:adc [:imm 14]] [:sta :rt/temp]
                             [:lda player-y] [:cmp :rt/temp]
                             (gen/when-flag
                              :no-carry
                              ;; touching. Were they above it a frame ago? (their feet then no lower than its top, nearly)
                              [:lda :rt/temp] [:cmp :cave-feet]
                              (gen/if-flag :carry
                                           [(play-sound :hit)
                                            (objects/remove-it things)
                                            (platformer/bounce {:vy :cave/vy :on-ground :cave/on-ground} cave-bounce)]
                                           (call hurt-by-beetle)))))]}))])))

  (def draw-cave-things
    (sub/sub
     :draw-cave-things
     "Every coin and beetle that's on the screen: a beetle faces the way it walks."
     (let [with-y {:with :y}
           beetle (fn [flipped?]
                    (for [name [:beetle-a :beetle-b]]
                      (shifted ((if flipped? tileset/sprites-flipped tileset/sprites)
                                art/sprite-tiles name beetle-palette)
                               0 12)))
           coin (shifted (tileset/sprites art/sprite-tiles :coin art/coin-slot) 4 8)]
       [(objects/each-rotating
         things
         (rt/on-screen x16
                       (objects/by-type
                        things
                        {:coin (rt/metasprite :rt/sx (field :y) coin with-y)
                         :beetle [(gen/with-operand :lda (field :dir))
                                  (gen/if-flag :zero
                                               (rt/animated :rt/sx (field :y) (beetle false) (assoc with-y :every 8))
                                               (rt/animated :rt/sx (field :y) (beetle true) (assoc with-y :every 8)))]})))]))))

(defn- cave-sprite-colors
  "Inside draw-screen: the beetle's colors, in the guests' sprite palette (the coins use a shared one)."
  []
  [(video-address (+ 0x3F11 (* 4 art/guest-slot)))
   (for [color art/cave-sprite-palette]
     [[:lda [:imm color]] [:sta :ppudata]])])

(def start-cave
  [(gen/move16 :cave/x [:imm (bit-and (* 256 (:x cave/start)) 0xFFFF)])
   (gen/move [:+ :cave/x 2] [:imm (bit-shift-right (:x cave/start) 8)])
   (gen/move16 :cave/y [:imm (gen/fixed (:y cave/start))])
   (gen/move16 :cave/vx [:imm 0])
   (gen/move16 :cave/vy [:imm 0])
   (gen/move :cave/on-ground [:imm 0])
   (platformer/smb-start cave-body cave-physics)
   (gen/move :cave-feet [:imm (+ (:y cave/start) 32)])
   (gen/move :facing [:imm (.indexOf art/directions :right)])
   (gen/move :pose [:imm 0])
   (gen/move :slant [:imm 0])
   (gen/move :walk [:imm 0])
   ;; the coins and beetles, as the level has them (the coins already taken stay taken)
   (objects/clear things)
   (gen/fill :thing/dir (:size things) [:imm 0])
   (objects/spawn-all things :cave-things)
   (gen/move :coin-index [:imm 0])
   (let [field #(objects/field things %)]
     (objects/each
      things
      (objects/by-type
       things
       {:coin [[:lda :coin-index]
               (gen/with-operand :sta (field :dir))      ; (so it knows which it is)
               (repeat 3 [:lsr :a])
               [:tay]
               [:lda :coin-index]
               [:and [:imm 7]]
               [:tax]
               [:lda :bit-of :x]
               [:and :coins-taken :y]
               (gen/when-flag :not-zero
                              (objects/slot)
                              (objects/remove-it things))
               [:inc :coin-index]]})))])

(def leave-cave
  "On the way out of the cave: back in the world, at the door that leads
  here (`world/cave-mouth`). It's the cave's :exit action, not done when the
  door is walked into, because the rest of that frame still draws the
  player where they were in the cave."
  (let [{:keys [screen x y facing]} world/cave-mouth]
    [(gen/move :screen [:imm (world/screen-number screen)])
     (gen/move16 :player/x [:imm (gen/fixed x)])
     (gen/move16 :player/y [:imm (gen/fixed y)])
     (gen/move :facing [:imm (.indexOf art/directions facing)])]))

(def move-in-cave
  (sub/sub
   :move-in-cave
   "Left and Right walk, and B runs, A jumps (as high as it's held), all the way
  Super Mario Bros. does it (platformer/smb-move; see `cave-physics`), and
  platformer/move-body does the rest. The door at the end
  leads out; falling out of the bottom of the screen costs a heart, and the
  cave starts again (none left: game over)."
   [(rt/when-held :right (gen/move :facing [:imm (.indexOf art/directions :right)]))
    (rt/when-held :left (gen/move :facing [:imm (.indexOf art/directions :left)]))
    (platformer/smb-move cave-body cave-physics (play-sound :jump))
    (platformer/move-body cave-body)
    ;; the door: is the player's middle in it?
    (rt/probe (gen/whole16 :cave/x) 8 (gen/whole :cave/y) 24)
    (rt/on-kinds [:door] (rt/transition :screen))
    ;; a pit: the floor of the level is a row of rock under the last row of the map, so a
    ;; player (32 high) can't get further than 208; they're past the floor once they're
    ;; below where they stand on it (176)
    [:lda (gen/whole :cave/y)]
    [:cmp [:imm 192]]
    (gen/when-flag :carry
                   (lose-heart)
                   (gen/if-flag :zero (rt/transition :title) (rt/restart)))]))

(def show-in-cave
  (sub/sub
   :show-in-cave
   "Point the camera at the player, and put them where they are on the screen,
  in the pictures of the walk (see `move-player`): standing, or the legs
  of a step when jumping or running."
   [(rt/follow (gen/whole16 :cave/x) 120 :cave)
    [:sec]
    [:lda (gen/whole :cave/x)]
    [:sbc :camera/x]
    [:sta (gen/whole :player/x)]
    (gen/move (gen/lo :player/x) [:imm 0])
    [:lda (gen/whole :cave/y)]
    [:sta (gen/whole :player/y)]
    [:lda :cave/on-ground]
    (gen/if-flag :zero
                 (gen/move :pose [:imm 1])
                 [[:lda (gen/hi :cave/vx)]
                  [:ora (gen/lo :cave/vx)]
                  (gen/if-flag :zero
                               (gen/move :pose [:imm 0])
                               [[:lda :rt/frame]
                                (repeat frames-per-step [:lsr :a])
                                [:and [:imm 3]]
                                [:clc] [:adc [:imm 1]]
                                [:sta :pose]])])]))

(def cave-state
  "Being in the cave: a side-on level that scrolls."
  {:enter  [start-cave
            (rt/draw-screen
             (video-address 0x3F00)
             [[:lda [:imm 0x0F]] [:sta :ppudata]]
             (rt/follow (gen/whole16 :cave/x) 120 :cave)
             (rt/show-tiles :cave)
             (rt/level :cave)
             (cave-palettes)
             (cave-sprite-colors))]
   :exit   leave-cave
   :update [(call move-in-cave)
            [:lda :invincible]
            (gen/when-flag :not-zero [:dec :invincible])
            (call update-cave-things)
            ;; (where their feet are now is where they were, next frame)
            [:lda (gen/whole :cave/y)] [:clc] [:adc [:imm 32]] [:sta :cave-feet]
            (call show-in-cave)
            (call bring-enemies-back)
            (call draw-player-unless-flickering)
            (call draw-cave-things)
            (call draw-hearts)
            (call draw-coin-counter)]})

(def talk
  "Reading a message. A or B hurries it along, and at the end goes back to the screen (which draws itself
  again, over the window). Everyone stands where they were."
  {:enter  box-enter
   :update [(call draw-player)
            (call draw-characters)
            (call draw-hearts)
            (call draw-coin-counter)
            (call say)]})

(def items-screen
  "The items screen. A eats the item the cursor's on, if it can be eaten. Start or B goes back to the screen."
  {:enter  [(rt/draw-screen (rt/show-tiles nil) (item-palettes) (rt/background :items) draw-icons)
            (gen/move :redraw [:imm 1])]
   :update [(call move-cursor)
            [:lda :redraw]
            (gen/when-flag :not-zero
                           (call show-item-text)
                           (gen/move :redraw [:imm 0]))
            (call draw-cursor)
            (call draw-hearts)
            (rt/when-pressed :a (call eat))
            (rt/when-pressed :start (rt/transition :screen))
            (rt/when-pressed :b (rt/transition :screen))]})

;; ---------------------------------------------------------------------------
;; The debugger's overlay

(def overlays
  [{:name "Feet"
    :doc "The box of the player's feet, the only part that bumps into things."
    :draw (fn [{:keys [player] state :rt.state}]
            (when (= state :screen)
              (let [{:keys [left top right bottom]} feet]
                [[:rect {:x (+ (:x player) left) :y (+ (:y player) top)
                         :w (- (inc right) left) :h (- (inc bottom) top)
                         :color :lime :label "feet"}]])))}
   {:name "Swing"
    :doc "Where the stick or the sword hits, while it's swinging."
    :draw (fn [{:keys [player facing swing items] state :rt.state}]
            (when (and (= state :screen) (pos? (or swing 0)))
              (let [direction (if (number? facing) (nth art/directions facing) facing)
                    [x1 y1 x2 y2] (if (contains? (set (if (map? items) (keys (filter val items)) items)) :sword)
                                    (slash-box direction (max 1 (slash-stage swing)))
                                    (swing-box direction))]
                [[:rect {:x (+ (:x player) x1) :y (+ (:y player) y1)
                         :w (inc (- x2 x1)) :h (inc (- y2 y1))
                         :color :red :label "stick"}]])))}])

(def tile-banks
  "The sets of 256 tiles that backgrounds are drawn from, besides `art/tiles`: {name tiles}, one for each
  area of the world, the cave's and the title's."
  (let [areas (map (fn [[area {:keys [tiles]}]] [area tiles]) world/areas)]
    (when-let [taken (some #{:cave :title-picture} (map first areas))]
      (throw (ex-info (str "An area can't be called " taken ": that's the name of other tiles") {})))
    (into (array-map) (concat areas [[:cave cave/tiles] [:title-picture title-screen/tiles]]))))

(defn build
  "Build the cartridge. Returns {:rom the .nes file's bytes, :name, ...}.
  `:songs`: the music, if not poco.music/songs."
  [& {:keys [songs] :or {songs music/songs}}]
  (rt/program
   {:name "poco.nes"
    :variables (cond-> (variables) (seq songs) (into music/variables))
    :songs songs
    :tiles (:tiles art/tiles)
    :sprite-tiles (:tiles art/sprite-tiles)
    :tile-banks tile-banks
    :fixed (blocks/draw-blocks :screen-blocks)
    :palettes art/palettes
    :screens {:title title-screen/screen-data :items menu/screen-data :choose choose/screen-data}
    ;; the screens and the words are in banks of their own: they're copied out when they're needed
    :bank-tables (-> (room/bank-tables enemies) (into blocks/bank-tables) (assoc :messages {:messages talk/table}))
    :tables (merge
             {:cave-things (objects/placements things cave/things)
              ;; speeds by pace (see pace-speeds), as 8.8 numbers a byte each; pace 0 is never used
              :pace-lo (mapv #(bit-and 0xFF (gen/fixed %)) (cons 0 pace-speeds))
              :pace-hi (mapv #(bit-shift-right (gen/fixed %) 8) (cons 0 pace-speeds))
              :pace-diag-lo (mapv #(bit-and 0xFF (gen/fixed (* % 0.7071))) (cons 0 pace-speeds))
              :pace-diag-hi (mapv #(bit-shift-right (gen/fixed (* % 0.7071)) 8) (cons 0 pace-speeds))}
             art/picture-tables
             (enemy-tables)
             story/tables
             ;; the sword's slash: where it goes, by :facing (x in two bytes), and its picture by facing * 16 + :swing
             (let [places (map art/slash-places art/directions)]
               {:slash-x (mapv #(bit-and 0xFF (first %)) places)
                :slash-x-hi (mapv #(if (neg? (first %)) 0xFF 0) places)
                :slash-y (mapv #(bit-and 0xFF (second %)) places)
                :slash-pictures (vec (for [direction art/directions, left (range 16)
                                           :let [stage (max 1 (min art/slash-stages (slash-stage left)))]]
                                       (art/picture-number (art/slash-pieces direction stage))))
                ;; and where it hits (see `boxes`), the same way
                :slash-boxes (vec (for [direction art/directions, left (range 16)]
                                    (slash-box-number direction (max 1 (min art/slash-stages (slash-stage left))))))})
             ;; the button for each way to face, and the slant for each lot of buttons
             {:facing-buttons (mapv hw/buttons art/directions)
              :slant-of (let [slant-of (into {} (map-indexed (fn [i [a b]] [(bit-or (hw/buttons a) (hw/buttons b)) (inc i)])
                                                             [[:down :right] [:down :left] [:up :right] [:up :left]]))]
                          (mapv #(get slant-of % 0) (range 16)))}
             blocks/tables
             (room/tables)
             {:message-lo (mapv (fn [start] [:lo [:+ :messages start]]) talk/starts)
              :message-hi (mapv (fn [start] [:hi [:+ :messages start]]) talk/starts)
              :line-lo (mapv #(bit-and % 0xFF) line-addresses)
              :line-hi (mapv #(bit-shift-right % 8) line-addresses)}
             {:title-colors title-screen/colors
              :title-gleam title-screen/gleam
              ;; each player's, standing and then the four steps of the walk
              :title-pictures (vec (for [slot (range 4), step (range 5)]
                                     (art/picture-number (if (zero? step) (art/player-in-palette slot) (art/player-in-palette slot :left step)))))}
             {:player-colors choose/sprite-colors
              :choose-x choose/player-xs
              :choose-bob [0 1 2 1]}
             {:item-palettes menu/palettes
              :bit-of menu/bit-of
              :slot-x (mapv #(first (menu/slot-pixels %)) (range items/slots))
              :slot-y (mapv #(second (menu/slot-pixels %)) (range items/slots))
              :item-text menu/text-table
              :item-unknown menu/unknown})
    :levels {:cave cave/level}
    :metatiles cave/metatiles
    :overlays overlays
    :mapper :mmc1
    :initial :title
    :states (cond-> [[:title title]
                     [:screen screen]
                     [:items items-screen]
                     [:talk talk]
                     [:cave cave-state]
                     [:choose choose-player]]
              (seq songs) (music/with-music songs))}))
