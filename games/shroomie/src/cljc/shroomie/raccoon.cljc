(ns shroomie.raccoon
  "The raccoon between Shroomie and home.

  When the mushrooms reach his clearing the camera stops there, which keeps them in
  (they can't leave the screen), and he drops out of a tree. He throws a few bad acorns,
  gray ones, paws the ground, and charges to the other side; and again. A cap that hits him
  while he's standing makes him dizzy, and only then does it hurt to be landed on. (Any
  other time it's a bounce, and touching him is the end of you.) After three of those he
  runs away, and the camera's free.

  He's 48x48, so each of his pictures has 64 tiles of its own, and the cartridge
  switches them in (`show-tiles`): the last quarter of the sprites' tiles is his.

  Where he and his acorns are is counted from the screen's left side, in one byte: the
  screen doesn't move while they're there."
  (:require [cartridj.chr :as chr]
            [cartridj.mmc3 :as mmc3]
            [cartridj.runtime :as rt]
            [cartridj.sound :as sound]
            [shroomie.art :as art]
            [shroomie.forest :as forest]
            [shroomie.mushroom :as mushroom]
            [shroomie.pictures :as pictures]
            [shroomie.sounds :refer [sounds]]
            [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(def states
  {0 :waiting 1 :landing
   2 :standing 3 :winding-up 4 :thrown 5 :pawing    ; a cap makes him dizzy in these
   6 :charging 7 :dizzy
   8 :squashed 9 :fleeing 10 :gone})

(def ^:private state-number (into {} (map (fn [[n k]] [k n])) states))

(defn state [s] [:imm (state-number s)])

(def hits-to-win 3)

(def ^:private ground (+ 16 (:y forest/start)))
(def ^:private top "Where he is when he's on the ground." (- ground 48))
(def ^:private left-end 4)
(def ^:private right-end 204)
(def ^:private nuts "How many bad acorns there can be at once." 2)

(def variables
  [[:boss {:state [:enum states] :timer :u8
           :x :u8.8 :y :u8
           :flip :u8                       ; $40 when he's facing left
           :hits :u8 :throws :u8           ; throws left before he charges
           :speed :u16                     ; of a charge, in 256ths of a pixel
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
;; His pictures

(def pose {:stand 0 :wind-up 1 :throw 2 :run 3 :dizzy 5 :squashed 7})

(def ^:private first-tile 192)

(when (> (count pictures/sprite-tiles) first-tile)
  (throw (ex-info (str "The raccoon needs the last 64 sprite tiles, and " (count pictures/sprite-tiles) " are used") {})))

(def tile-banks
  "Four of his pictures' tiles to a bank of 256. As :tile-banks they're meant for
  backgrounds, but it's the same to the cartridge."
  (vec (map-indexed
        (fn [i poses]
          [(keyword (str "raccoon-" i))
           (vec (mapcat (fn [{:keys [tiles]}] (concat (map chr/tile tiles) (repeat (- 64 (count tiles)) chr/blank))) poses))])
        (partition-all 4 art/raccoon))))

(def ^:private bytes-each "Of a picture, in :raccoon-sprites: x, y, tile and attributes for each sprite."
  (* 4 (apply max (map (comp count :sprites) art/raccoon))))

(def tables
  (let [offsets (map #(* bytes-each %) (range (count art/raccoon)))]
    {:raccoon-sprites (vec (mapcat (fn [{:keys [sprites]}]
                                     (take bytes-each (concat (mapcat (fn [[x y tile flips palette]]
                                                                        [x y (+ first-tile tile) (bit-or flips palette)])
                                                                      sprites)
                                                              (repeat 0))))
                                   art/raccoon))
     :raccoon-counts (mapv (comp count :sprites) art/raccoon)
     :raccoon-low (mapv #(bit-and % 0xFF) offsets)
     :raccoon-high (mapv #(bit-shift-right % 8) offsets)}))

(def show-tiles
  "Code that switches in the tiles of the picture that was drawn last. It's for the start
  of a frame: the PPU hasn't come to him yet, and it's that picture it has the sprites of."
  [[:lda :boss/pose] [:clc] [:adc [:imm 8]]     ; (the cartridge's first 8 KB of tiles are the game's)
   (mmc3/switch-tiles 0x1C00)])

(defn- colors [palette] (apply rt/queue 0x3F1D (for [c palette] [:imm c])))

(def draw
  (sub/sub
   :draw-raccoon
   "Draw him. There can be more sprites side by side than the PPU shows (8), so every other frame
  he's drawn from the other end, and what's missing flickers."
   (let [done (asm/genlabel "drawn")
         again (asm/genlabel "sprite")
         skip (asm/genlabel "past-the-side")]
     [[:lda :boss/state] [:beq done]
      [:cmp (state :gone)] [:beq done]
      [:ldy :boss/pose]
      [:clc]
      [:lda [:imm [:lo :raccoon-sprites]]] [:adc :raccoon-low :y] [:sta :rt/pointer]
      [:lda [:imm [:hi :raccoon-sprites]]] [:adc :raccoon-high :y] [:sta [:+ :rt/pointer 1]]
      [:lda :raccoon-counts :y] [:sta :boss/left]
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
      [:stx :rt/oam-next]
      [:label done]])))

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
;; Beginning

(def put-back
  (sub/sub
   :raccoon-put-back
   "He's waiting, unhurt, and the sprites' last palette is the beetles'. For after the screen's drawn."
   [(gen/fill :nut-on nuts [:imm 0])
    (gen/move :boss/state (state :waiting))
    (gen/move :boss/hits [:imm 0])
    (gen/move :boss/pose [:imm 0])
    (colors (:beetle art/sprite-palettes))]))

(def ^:private drop-in
  "The camera's there: in he comes, and from now on this is where they start."
  [(gen/move :checkpoint [:imm 1])
   (colors art/raccoon-palette)
   (gen/move :boss/state (state :landing))
   (gen/move :boss/timer [:imm 60])
   (gen/move16 :boss/x [:imm (gen/fixed right-end)])
   (gen/move :boss/y [:imm 0])
   (gen/move :boss/flip [:imm 0x40])
   (gen/move :boss/throws [:imm 2])
   (sound/play (:fall sounds))])

;; ---------------------------------------------------------------------------
;; What he does

(defn- go-to "Be in state `s` for `frames`." [s frames]
  [(gen/move :boss/state (state s))
   (gen/move :boss/timer [:imm frames])])

(defn- look-like
  "His picture, or the first of two that change every 2^`every` frames."
  ([p] (gen/move :boss/pose [:imm (pose p)]))
  ([p every]
   [[:lda :rt/frame] (repeat every [:lsr :a]) [:and [:imm 1]]
    [:clc] [:adc [:imm (pose p)]] [:sta :boss/pose]]))

(defn- after "Count down, and run `then` when it's over." [& then]
  [[:dec :boss/timer] (apply gen/when-flag :zero then)])

(def ^:private aim
  "Where the mushroom he's throwing at is, across the screen, in A: they take turns, if both are there."
  (let [second (asm/genlabel "at-second") done (asm/genlabel "aimed")]
    [[:lda :player/mode] [:cmp (mushroom/mode :playing)] [:bne second]
     [:lda :partner/mode] [:cmp (mushroom/mode :playing)]
     (gen/when-flag :equal [:lda :boss/throws] [:lsr :a] [:bcs second])
     [:lda (gen/lo mushroom/player-x)] [:sec] [:sbc :camera/x] [:jmp done]
     [:label second]
     [:lda (gen/lo mushroom/partner-x)] [:sec] [:sbc :camera/x]
     [:label done]]))

(def ^:private throw-nut
  (sub/sub
   :throw-nut
   "Throw a bad acorn at where a mushroom is now. It's in the air for about 64 frames,
  so it goes a 64th of the way in each: in 256ths of a pixel, 4 times as far as it is."
   [[:ldx [:imm 0]]
    [:lda :nut-on]
    (gen/when-flag :not-zero [:inx])
    [:lda [:imm 1]] [:sta :nut-on :x]
    [:lda (gen/whole :boss/x)] [:clc] [:adc [:imm 16]] [:sta :nut-x :x]
    [:lda [:imm 146]] [:sta :nut-y :x]
    [:lda [:imm 0xFD]] [:sta :nut-vy :x]
    [:lda [:imm 0]] [:sta :nut-vy-part :x] [:sta :nut-y-part :x] [:sta :nut-x-part :x]
    [:sta :nut-left :x] [:sta :nut-speed :x]
    aim
    [:sec] [:sbc :nut-x :x]
    (gen/when-flag :no-carry
      [:eor [:imm 0xFF]] [:clc] [:adc [:imm 1]]
      [:inc :nut-left :x])
    (repeat 2 [[:asl :a] [:rol :nut-speed :x]])
    [:sta :nut-speed-part :x]
    (sound/play (:throw sounds))]))

(def ^:private move-nuts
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
        [:cmp [:imm (- ground 8)]]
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

(defn- run
  "A step of a charge, and `at-end` if that brings him to the end he's facing."
  [at-end]
  [[:lda :boss/flip]
   (gen/if-flag :zero
     [(gen/add16 :boss/x :boss/speed)
      [:lda (gen/whole :boss/x)] [:cmp [:imm right-end]]
      (gen/when-flag :carry
        (gen/move16 :boss/x [:imm (gen/fixed right-end)])
        [:jmp at-end])]
     [(gen/sub16 :boss/x :boss/speed)
      [:lda (gen/whole :boss/x)] [:cmp [:imm (inc left-end)]]
      (gen/when-flag :no-carry
        (gen/move16 :boss/x [:imm (gen/fixed left-end)])
        [:jmp at-end])])])

(def act
  (sub/sub
   :raccoon-act
   "A frame of him, and of his acorns."
   (let [done (asm/genlabel "acted")
         turn (asm/genlabel "other-side")
         is (fn [s & then] [[:lda :boss/state] [:cmp (state s)] (gen/when-flag :equal then [:jmp done])])]
     [(call move-nuts)
      (is :gone)
      (is :waiting
        (gen/compare16 :focus/x [:imm forest/arena-focus])
        (gen/when-flag :equal drop-in))
      (is :landing
        (look-like :stand)
        [:lda :boss/y] [:cmp [:imm top]]
        (gen/if-flag :no-carry
          [(gen/add :boss/y [:imm 6])
           [:cmp [:imm top]]
           (gen/when-flag :carry (sound/play (:stomp sounds)))]
          [;; flat for a moment
           [:lda :boss/timer] [:cmp [:imm 48]]
           (gen/when-flag :carry (look-like :squashed))
           (after (go-to :standing 20))]))
      (is :standing
        (look-like :stand)
        (after
          [:lda :boss/throws]
          (gen/if-flag :zero
            (go-to :pawing 40)
            (go-to :winding-up 26))))
      (is :winding-up
        (look-like :wind-up)
        (after
          [:dec :boss/throws]
          (call throw-nut)
          (go-to :thrown 22)))
      (is :thrown
        (look-like :throw)
        (after (go-to :standing 24)))
      (is :pawing
        (look-like :run 1)
        (after
          ;; 2 pixels a frame, and half a one more each time he's been hurt
          (gen/move :boss/speed [:imm 0])
          [:lda :boss/hits] [:lsr :a] [:ror :boss/speed]
          [:clc] [:adc [:imm 2]] [:sta [:+ :boss/speed 1]]
          (sound/play (:fall sounds))
          (go-to :charging 0)))
      (is :charging
        (look-like :run 2)
        (run turn)
        [:jmp done]
        [:label turn]
        [:lda :boss/flip] [:eor [:imm 0x40]] [:sta :boss/flip]
        (gen/move :boss/throws [:imm 2])
        (go-to :standing 30))
      (is :dizzy
        (look-like :dizzy 3)
        (after (go-to :standing 10)))
      (is :squashed
        (look-like :squashed)
        (after
          [:lda :boss/hits] [:cmp [:imm hits-to-win]]
          (gen/if-flag :carry
            [(gen/move :boss/flip [:imm 0])
             (sound/play (:hurt sounds))
             (go-to :fleeing 0)]
            (go-to :pawing 30))))
      ;; fleeing: off the right side
      (look-like :run 2)
      (gen/add (gen/whole :boss/x) [:imm 3])
      (gen/when-flag :carry (gen/move :boss/state (state :gone)))
      [:label done]])))

;; ---------------------------------------------------------------------------
;; Meeting him

(def ^:private touching
  (sub/sub
   :touching-raccoon
   "Is what's at :hit (16x16) touching him? The carry flag says. Uses A."
   (let [no (asm/genlabel "apart") done (asm/genlabel "touched")]
     [[:lda :hit/x] [:sec] [:sbc (gen/whole :boss/x)] [:clc] [:adc [:imm 5]]
      [:cmp [:imm 43]] [:bcs no]
      (gen/move :boss/left [:imm (+ top 6)])          ; (not being drawn now: it's free) his head
      [:lda :boss/state] [:cmp (state :charging)]
      (gen/when-flag :equal (gen/move :boss/left [:imm (+ top 11)]))
      [:lda :hit/y] [:clc] [:adc [:imm 15]] [:cmp :boss/left]     ; its feet
      [:jmp done]
      [:label no] [:clc]
      [:label done]])))

(def ^:private touching-nut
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

(def ^:private meet-cap
  (sub/sub
   :raccoon-meet-cap
   "The cap of the mushroom in :player: it knocks bad acorns away, and bounces off him. If he's standing, he's dizzy."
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
        [:lda :boss/state] [:cmp (state :charging)]
        (gen/when-flag :no-carry
          (sound/play (:stomp sounds))
          (go-to :dizzy 150))))]))

(def ^:private bump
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
   (sound/play (:stomp sounds))])

(def meet
  (sub/sub
   :meet-raccoon
   "What he and his acorns do to the mushroom in :player, and the other way round."
   (let [done (asm/genlabel "met")
         hurt (asm/genlabel "hurt")
         beside (asm/genlabel "beside")]
     [[:lda :boss/state]
      [:cmp (state :standing)] (gen/when-flag :no-carry [:jmp done])
      [:cmp (state :squashed)] (gen/when-flag :carry [:jmp done])
      [:lda :player/cap]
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
      [:lda :boss/state] [:cmp (state :dizzy)]
      (gen/when-flag :equal
        [:inc :boss/hits]
        (sound/play (:stomp sounds))
        (go-to :squashed 40))
      [:jmp done]
      [:label beside]
      [:lda :boss/state] [:cmp (state :dizzy)]
      (gen/when-flag :equal [:jmp done])               ; he's harmless now
      (mushroom/when-rolling bump [:jmp done])
      [:label hurt]
      (call mushroom/be-hurt)
      [:label done]])))
