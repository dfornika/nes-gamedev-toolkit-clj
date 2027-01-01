(ns shroomie.boss
  "What the raccoon and the squirrel have in common: being 48x48, throwing bad acorns, and being
  knocked dizzy by a cap and then jumped on, three times. What each of them does is in shroomie.raccoon and
  shroomie.squirrel. There's only ever one about, so they share their variables; each has states of his own.

  A picture of 48x48 has 64 tiles of its own, and the cartridge switches them in (`show-tiles`): the
  last quarter of the sprites' tiles is the boss's.

  Where he and his acorns are is counted from the screen's left side, in one byte: the
  screen doesn't move while he's there."
  (:require [cartridj.chr :as chr]
            [cartridj.mmc3 :as mmc3]
            [cartridj.runtime :as rt]
            [cartridj.sound :as sound]
            [shroomie.art :as art]
            [shroomie.mushroom :as mushroom]
            [shroomie.pictures :as pictures]
            [shroomie.sounds :refer [sounds]]
            [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(def states
  "The raccoon's, and then the squirrel's. Whoever's :gone, it's 10."
  {0 :waiting 1 :landing
   2 :standing 3 :winding-up 4 :thrown 5 :pawing    ; a cap makes him dizzy in these
   6 :charging 7 :dizzy
   8 :squashed 9 :fleeing 10 :gone
   11 :squirrel/waiting 12 :squirrel/arriving
   13 :squirrel/sitting 14 :squirrel/winding-up 15 :squirrel/thrown 16 :squirrel/crouching      ; and in these
   17 :squirrel/leaping 18 :squirrel/knocked-off 19 :squirrel/dizzy
   20 :squirrel/squashed 21 :squirrel/fleeing 22 :squirrel/beaten})

(def ^:private state-number (into {} (map (fn [[n k]] [k n])) states))

(defn state [s] [:imm (or (state-number s) (throw (ex-info (str "No state " s) {})))])

(def hits-to-win 3)

(defn go-to "Be in state `s` for `frames`." [s frames]
  [(gen/move :boss/state (state s))
   (gen/move :boss/timer [:imm frames])])

(defn after "Count down, and run `then` when it's over." [& then]
  [[:dec :boss/timer] (apply gen/when-flag :zero then)])

(def ^:private nuts "How many bad acorns there can be at once." 2)

(def variables
  [[:boss {:state [:enum states] :timer :u8
           :x :u8.8 :y :u8
           :flip :u8                       ; $40 when he's facing left
           :hits :u8 :throws :u8           ; throws left before he charges
           :speed :u16                     ; of a charge, in 256ths of a pixel
           :floor :u8                      ; how far down an acorn of his is gone
           :pose :u8
           :at :u8 :step :u8 :left :u8}]   ; for drawing him
   [:hit {:x :u8 :y :u8}]                  ; what might be touching him, on the screen
   [:nut-on [:array nuts :u8]]
   [:nut-x [:array nuts :u8]] [:nut-x-part [:array nuts :u8]]
   [:nut-y [:array nuts :u8]] [:nut-y-part [:array nuts :u8]]
   [:nut-vy [:array nuts :u8]] [:nut-vy-part [:array nuts :u8]]
   [:nut-speed [:array nuts :u8]] [:nut-speed-part [:array nuts :u8]]
   [:nut-left [:array nuts :u8]]])

;; ---------------------------------------------------------------------------
;; Their pictures

(def ^:private pictures-of-them (vec (concat art/raccoon art/squirrel)))

(def first-pose "The number of each one's first picture." {:raccoon 0 :squirrel (count art/raccoon)})

(def ^:private first-tile 192)

(when (> (count pictures/sprite-tiles) first-tile)
  (throw (ex-info (str "A boss needs the last 64 sprite tiles, and " (count pictures/sprite-tiles) " are used") {})))

(def tile-banks
  "Four of their pictures' tiles to a bank of 256. As :tile-banks they're meant for
  backgrounds, but it's the same to the cartridge."
  (vec (map-indexed
        (fn [i poses]
          [(keyword (str "boss-" i))
           (vec (mapcat (fn [{:keys [tiles]}] (concat (map chr/tile tiles) (repeat (- 64 (count tiles)) chr/blank))) poses))])
        (partition-all 4 pictures-of-them))))

(def ^:private bytes-each "Of a picture, in :boss-sprites: x, y, tile and attributes for each sprite."
  (* 4 (apply max (map (comp count :sprites) pictures-of-them))))

(def tables
  (let [offsets (map #(* bytes-each %) (range (count pictures-of-them)))]
    {:boss-sprites (vec (mapcat (fn [{:keys [sprites]}]
                                     (take bytes-each (concat (mapcat (fn [[x y tile flips palette]]
                                                                        [x y (+ first-tile tile) (bit-or flips palette)])
                                                                      sprites)
                                                              (repeat 0))))
                                   pictures-of-them))
     :boss-counts (mapv (comp count :sprites) pictures-of-them)
     :boss-low (mapv #(bit-and % 0xFF) offsets)
     :boss-high (mapv #(bit-shift-right % 8) offsets)}))

(def show-tiles
  "Code that switches in the tiles of the picture that was drawn last. It's for the start
  of a frame: the PPU hasn't come to him yet, and it's that picture it has the sprites of."
  [[:lda :boss/pose] [:clc] [:adc [:imm 8]]     ; (the cartridge's first 8 KB of tiles are the game's)
   (mmc3/switch-tiles 0x1C00)])

(defn colors "Have the sprites' last palette be this." [palette]
  (apply rt/queue 0x3F1D (for [c palette] [:imm c])))

(def draw
  (sub/sub
   :draw-boss
   "Draw him. There can be more sprites side by side than the PPU shows (8), so every other frame
  he's drawn from the other end, and what's missing flickers."
   (let [again (asm/genlabel "sprite")
         skip (asm/genlabel "past-the-side")]
     [[:ldy :boss/pose]
      [:clc]
      [:lda [:imm [:lo :boss-sprites]]] [:adc :boss-low :y] [:sta :rt/pointer]
      [:lda [:imm [:hi :boss-sprites]]] [:adc :boss-high :y] [:sta [:+ :rt/pointer 1]]
      [:lda :boss-counts :y] [:sta :boss/left]
      (gen/move :boss/at [:imm 0])
      (gen/move :boss/step [:imm 4])
      [:lda :rt/frame] [:lsr :a]
      (gen/when-flag :carry
        [:ldx :boss/left] [:dex] [:txa] [:asl :a] [:asl :a] [:sta :boss/at]
        (gen/move :boss/step [:imm 0xFC]))
      [:ldx :rt/oam-next]
      [:label again]
      [:ldy :boss/at]
      [:lda :boss/flip]
      (gen/if-flag :zero
        [:lda [:ind :rt/pointer] :y]
        [[:lda [:imm 40]] [:sec] [:sbc [:ind :rt/pointer] :y]])
      [:clc] [:adc (gen/whole :boss/x)]
      [:bcs skip]
      [:sta [:+ :oam 3] :x]
      [:iny] [:lda [:ind :rt/pointer] :y] [:clc] [:adc :boss/y] [:sec] [:sbc [:imm 1]] [:sta :oam :x]
      [:iny] [:lda [:ind :rt/pointer] :y] [:sta [:+ :oam 1] :x]
      [:iny] [:lda [:ind :rt/pointer] :y] [:eor :boss/flip] [:sta [:+ :oam 2] :x]
      [:inx] [:inx] [:inx] [:inx]
      [:label skip]
      [:lda :boss/at] [:clc] [:adc :boss/step] [:sta :boss/at]
      [:dec :boss/left]
      [:bne again]
      [:stx :rt/oam-next]])))

(def draw-nuts
  (sub/sub
   :draw-nuts
   "Draw the bad acorns, turning over."
   (for [i (range nuts)]
     [[:lda [:+ :nut-on i]]
      (gen/when-flag :not-zero
        (gen/move :rt/sx [:+ :nut-x i])
        (gen/move :draw/y [:+ :nut-y i])
        (gen/move :draw/picture [:imm (pictures/picture :acorn)])
        (gen/move :draw/palette [:imm 3])
        [:lda :rt/frame] [:asl :a] [:asl :a] [:asl :a] [:and [:imm 0x40]] [:sta :draw/flip]
        (call pictures/draw-picture))])))

;; ---------------------------------------------------------------------------
;; Throwing acorns

(defn no-nuts "None in the air." [] (gen/fill :nut-on nuts [:imm 0]))

(defn aim
  "Where the mushroom he's throwing at is, across the screen, in A: they take turns, if both are there."
  []
  (let [second (asm/genlabel "at-second") done (asm/genlabel "aimed")]
    [[:lda :player/mode] [:cmp (mushroom/mode :playing)] [:bne second]
     [:lda :partner/mode] [:cmp (mushroom/mode :playing)]
     (gen/when-flag :equal [:lda :boss/throws] [:lsr :a] [:bcs second])
     [:lda (gen/lo mushroom/player-x)] [:sec] [:sbc :camera/x] [:jmp done]
     [:label second]
     [:lda (gen/lo mushroom/partner-x)] [:sec] [:sbc :camera/x]
     [:label done]]))

(defn throw-nut
  "A subroutine, `name`: throw a bad acorn at where a mushroom is now, from `y`, going `vy` down (or up, as it'll be
  less than 0). It should be in the air for about 64 frames, as it goes a 64th of the way in each: in 256ths of a pixel,
  4 times as far as it is."
  [name y vy]
  (sub/sub
   name
   "Throw a bad acorn at where a mushroom is now."
   [[:ldx [:imm 0]]
    [:lda :nut-on]
    (gen/when-flag :not-zero [:inx])
    [:lda [:imm 1]] [:sta :nut-on :x]
    [:lda (gen/whole :boss/x)] [:clc] [:adc [:imm 16]] [:sta :nut-x :x]
    [:lda [:imm y]] [:sta :nut-y :x]
    [:lda [:imm [:hi (gen/fixed vy)]]] [:sta :nut-vy :x]
    [:lda [:imm [:lo (gen/fixed vy)]]] [:sta :nut-vy-part :x]
    [:lda [:imm 0]] [:sta :nut-y-part :x] [:sta :nut-x-part :x]
    [:sta :nut-left :x] [:sta :nut-speed :x]
    (aim)
    [:sec] [:sbc :nut-x :x]
    (gen/when-flag :no-carry
      [:eor [:imm 0xFF]] [:clc] [:adc [:imm 1]]
      [:inc :nut-left :x])
    (repeat 2 [[:asl :a] [:rol :nut-speed :x]])
    [:sta :nut-speed-part :x]
    (sound/play (:throw sounds))]))

(def move-nuts
  (sub/sub
   :move-nuts
   "The bad acorns fly, and are gone when they reach the ground or the side of the screen."
   [[:ldx [:imm (dec nuts)]]
    (gen/do-while :positive
      [:lda :nut-on :x]
      (gen/when-flag :not-zero
        [:lda :nut-vy-part :x] [:clc] [:adc [:imm 28]] [:sta :nut-vy-part :x]
        [:lda :nut-vy :x] [:adc [:imm 0]] [:sta :nut-vy :x]
        [:lda :nut-y-part :x] [:clc] [:adc :nut-vy-part :x] [:sta :nut-y-part :x]
        [:lda :nut-y :x] [:adc :nut-vy :x] [:sta :nut-y :x]
        [:cmp :boss/floor]
        (gen/when-flag :carry [:lda [:imm 0]] [:sta :nut-on :x])
        [:lda :nut-left :x]
        (gen/if-flag :zero
          [[:lda :nut-x-part :x] [:clc] [:adc :nut-speed-part :x] [:sta :nut-x-part :x]
           [:lda :nut-x :x] [:adc :nut-speed :x] [:sta :nut-x :x]
           [:cmp [:imm 241]]
           (gen/when-flag :carry [:lda [:imm 0]] [:sta :nut-on :x])]
          [[:lda :nut-x-part :x] [:sec] [:sbc :nut-speed-part :x] [:sta :nut-x-part :x]
           [:lda :nut-x :x] [:sbc :nut-speed :x] [:sta :nut-x :x]
           (gen/when-flag :no-carry [:lda [:imm 0]] [:sta :nut-on :x])]))
      [:dex])]))

;; ---------------------------------------------------------------------------
;; Meeting him

(def touching-nut
  (sub/sub
   :touching-nut
   "Is what's at :hit touching a bad acorn? If so that's gone, and the carry flag's set. Uses A and X."
   (let [next (asm/genlabel "next-nut") again (asm/genlabel "nut") done (asm/genlabel "nuts-done")]
     [[:ldx [:imm (dec nuts)]]
      [:label again]
      [:lda :nut-on :x] [:beq next]
      [:lda :hit/x] [:sec] [:sbc :nut-x :x] [:clc] [:adc [:imm 10]] [:cmp [:imm 21]] [:bcs next]
      [:lda :hit/y] [:sec] [:sbc :nut-y :x] [:clc] [:adc [:imm 10]] [:cmp [:imm 21]] [:bcs next]
      [:lda [:imm 0]] [:sta :nut-on :x]
      [:sec] [:bcs done]
      [:label next]
      [:dex] [:bpl again]
      [:clc]
      [:label done]])))

(defn meet-cap
  "A subroutine, `name`: the cap of the mushroom in :player knocks bad acorns away, and bounces off the boss, which
  does `then`. `touching` is the subroutine that says (with the carry) if what's at :hit is touching him."
  [name touching & then]
  (sub/sub
   name
   "The mushroom in :player's cap, and the boss."
   [(gen/move16 :hit/x (gen/whole16 :player/cap-x))    ; (both bytes, for a moment)
    (gen/sub16 :hit/x :camera/x)
    [:lda :hit/y]
    (gen/when-flag :zero                               ; on the screen
      (gen/move :hit/y :player/cap-y)
      (call touching-nut)
      (gen/when-flag :carry (sound/play (:stomp sounds)))
      (call touching)
      (gen/when-flag :carry
        [:lda :player/cap] [:cmp (mushroom/cap :out)]
        (gen/when-flag :equal
          (gen/move16 :player/cap-vx [:imm 0])
          (gen/move :player/cap (mushroom/cap :back)))
        then))]))

(def ^:private bump
  (sub/sub
   :bump-boss
   "Rolling into him does him no harm, nor the mushroom, who bounces back off."
   [(gen/move :player/rolling (mushroom/roll :leaping))
    (gen/move16 :player/vy [:imm (gen/fixed (- (:bump-speed mushroom/physics)))])
    (gen/move :player/thrown [:imm 1])
    [:lda :player/facing]
    (gen/if-flag :zero
      (gen/move16 :player/vx [:imm (gen/fixed -1.5)])
      (gen/move16 :player/vx [:imm (gen/fixed 1.5)]))
    [:lda :player/safe] [:cmp [:imm 30]]
    (gen/when-flag :no-carry (gen/move :player/safe [:imm 30]))       ; time to get clear
    (sound/play (:stomp sounds))]))

(defn meeting
  "What a boss and his acorns do to the mushroom in :player, and the other way round. :touching is as for
  `meet-cap`, and leaves the top of his head in :boss/left; :meet-cap is that subroutine. :dizzy? is code that
  ends with the zero flag set if he's dizzy: touching him does nothing then, and landing on him does `on-hit`."
  [{:keys [touching meet-cap dizzy? on-hit]}]
  (let [done (asm/genlabel "met")
        hurt (asm/genlabel "hurt")
        beside (asm/genlabel "beside")]
    [[:lda :player/cap]
     (gen/when-flag :not-zero (call meet-cap))
     [:lda (gen/lo mushroom/player-x)] [:sec] [:sbc :camera/x] [:sta :hit/x]
     (gen/move :hit/y (gen/whole :player/y))
     (call touching-nut)
     (gen/when-flag :carry [:jmp hurt])
     (call touching)
     (gen/when-flag :no-carry [:jmp done])
     ;; landing on him, or beside him?
     [:lda :player/on-ground] [:bne beside]
     [:lda (gen/hi :player/vy)] [:bmi beside]
     [:lda :hit/y] [:clc] [:adc [:imm 15]] [:sec] [:sbc :boss/left]
     [:cmp [:imm 14]] [:bcs beside]
     (mushroom/throw-up (:jump-speed mushroom/physics))
     (sound/play (:jump sounds))
     dizzy?
     (gen/when-flag :equal
       [:inc :boss/hits]
       (sound/play (:stomp sounds))
       on-hit)
     [:jmp done]
     [:label beside]
     dizzy?
     (gen/when-flag :equal [:jmp done])               ; he's harmless now
     (mushroom/when-rolling (call bump) [:jmp done])
     [:label hurt]
     (call mushroom/be-hurt)
     [:label done]]))
