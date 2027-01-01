(ns shroomie.squirrel
  "The squirrel in the bedroom, who thinks it's his.

  He's hoarding the room's acorns, and there's no going to bed while he's there. He sits on a ledge and throws
  a few, then leaps down and across the floor, getting his breath back wherever he lands, and up to the ledge
  on the other side. He crouches before each leap, and there's room to run underneath.

  As with the raccoon, a cap makes him dizzy, unless he's in the air, and only then does it hurt to be landed
  on; three times. On the floor he can be reached by anyone who waits. But a cap that gets to him on a ledge
  knocks him off it, which is sooner.

  Everywhere he goes is in `spots`. What he has in common with the raccoon is in shroomie.boss."
  (:require [cartridj.sound :as sound]
            [shroomie.art :as art]
            [shroomie.boss :as boss :refer [state go-to after]]
            [shroomie.mushroom :as mushroom]
            [shroomie.sounds :refer [sounds]]
            [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(def ^:private floor "Where he is when he's on the floor, in pixels down the room." (- 224 48))
(def ^:private ledge "And on a ledge." (- 144 48))

(def spots
  "Where he leaps to, one after another and round again: [x y]. He begins on the first."
  [[204 ledge] [128 floor] [52 floor] [4 ledge] [80 floor] [156 floor]])

(def ^:private leap-frames 40)
(def ^:private gravity "In 256ths of a pixel." 56)
(def ^:private throws "Acorns, each time he's on a ledge." 2)

(def variables
  [[:squirrel {:spot :u8 :vx :u16 :vy :u16 :y-part :u8}]])

(def pose
  (into {} (for [[k n] {:stand 0 :wind-up 1 :throw 2 :crouch 3 :leap 4 :dizzy 5 :squashed 7}]
             [k (+ (:squirrel boss/first-pose) n)])))

(defn- low [v] (bit-and v 0xFF))
(defn- high [v] (bit-and (bit-shift-right v 8) 0xFF))

(def tables
  (let [from (cons (last spots) spots)
        per-frame (fn [d] (quot (* 256 d) leap-frames))
        fallen (quot (* gravity leap-frames (inc leap-frames)) 2)      ; what gravity does in a leap
        vx (map (fn [[x _] [to _]] (per-frame (- to x))) from spots)
        vy (map (fn [[_ y] [_ to]] (quot (- (* 256 (- to y)) fallen) leap-frames)) from spots)]
    ;; (each is for the leap to that spot)
    {:squirrel-x (mapv first spots) :squirrel-y (mapv second spots)
     :squirrel-vx (mapv low vx) :squirrel-vx-hi (mapv high vx)
     :squirrel-vy (mapv low vy) :squirrel-vy-hi (mapv high vy)
     :squirrel-rest [64 48 36]                     ; to get his breath back, by how often he's been hurt
     :squirrel-head [10 10 10 20 13 10 10 34]}))   ; how far down each picture his head is

(defn- look-like
  "His picture, or the first of two that change every 2^`every` frames."
  ([p] (gen/move :boss/pose [:imm (pose p)]))
  ([p every]
   [[:lda :rt/frame] (repeat every [:lsr :a]) [:and [:imm 1]]
    [:clc] [:adc [:imm (pose p)]] [:sta :boss/pose]]))

;; ---------------------------------------------------------------------------
;; What he does

(def begin
  "Code for when the room's as it was: he's not here yet, and hasn't been hurt."
  [(boss/no-nuts)
   (go-to :squirrel/waiting 30)
   (gen/move :boss/hits [:imm 0])
   (gen/move :boss/pose [:imm (pose :stand)])])

(defn- when-on-ledge "Run `then` if the spot he's on is a ledge, otherwise `else`." [then else]
  [[:ldx :squirrel/spot] [:lda :squirrel-y :x] [:cmp [:imm ledge]]
   (gen/if-flag :equal then else)])

(def ^:private settle
  (sub/sub
   :squirrel-settle
   "He's on a spot: a ledge to throw from, or the floor to rest on."
   [(when-on-ledge
      [(gen/move :boss/throws [:imm throws])
       (go-to :squirrel/sitting 24)]
      [(gen/move :boss/throws [:imm 0])
       [:ldx :boss/hits] [:lda :squirrel-rest :x]
       [:sta :boss/timer]
       (gen/move :boss/state (state :squirrel/sitting))])]))

(def ^:private set-off
  (sub/sub
   :squirrel-set-off
   "Leap to the next spot, facing it."
   [[:ldx :squirrel/spot] [:inx] [:cpx [:imm (count spots)]]
    (gen/when-flag :equal [:ldx [:imm 0]])
    [:stx :squirrel/spot]
    (for [[v from] {(gen/lo :squirrel/vx) :squirrel-vx (gen/lo :squirrel/vy) :squirrel-vy (gen/hi :squirrel/vy) :squirrel-vy-hi}]
      [[:lda from :x] [:sta v]])
    [:lda [:imm 0]] [:sta :squirrel/y-part] [:sta (gen/lo :boss/x)]
    [:lda :squirrel-vx-hi :x] [:sta (gen/hi :squirrel/vx)]
    [:lsr :a] [:and [:imm 0x40]] [:sta :boss/flip]           ; (less than 0 is to the left)
    (sound/play (:jump sounds))
    (go-to :squirrel/leaping leap-frames)]))

(def ^:private fly
  (sub/sub
   :squirrel-fly
   "A frame of a leap, which ends exactly on the spot. The zero flag says it has."
   [(gen/add16 :boss/x :squirrel/vx)
    (gen/add16 :squirrel/vy [:imm gravity])
    [:lda :squirrel/y-part] [:clc] [:adc (gen/lo :squirrel/vy)] [:sta :squirrel/y-part]
    [:lda :boss/y] [:adc (gen/hi :squirrel/vy)] [:sta :boss/y]
    [:dec :boss/timer]
    (gen/when-flag :zero
      [:ldx :squirrel/spot]
      [:lda :squirrel-x :x] [:sta (gen/whole :boss/x)]
      [:lda :squirrel-y :x] [:sta :boss/y]
      (sound/play (:stomp sounds))
      [:lda [:imm 0]])]))

(def ^:private face
  "Look at whoever he's after."
  [(boss/aim)
   [:sec] [:sbc [:imm 16]] [:cmp (gen/whole :boss/x)]
   (gen/if-flag :carry [:lda [:imm 0]] [:lda [:imm 0x40]])
   [:sta :boss/flip]])

(def ^:private throw-nut (boss/throw-nut :squirrel-throw-nut (+ ledge 16) -2))

(def act
  (sub/sub
   :squirrel-act
   "A frame of him, and of his acorns."
   (let [done (asm/genlabel "acted")
         is (fn [s & then] [[:lda :boss/state] [:cmp (state s)] (gen/when-flag :equal then [:jmp done])])]
     [[:lda :boss/state] [:cmp (state :squirrel/waiting)]
      (gen/when-flag :no-carry [:rts])
      (call boss/move-nuts)
      (is :squirrel/waiting
        (after
          (boss/colors art/squirrel-palette)
          (let [[x _] (first spots)] (gen/move16 :boss/x [:imm (gen/fixed x)]))
          (gen/move :boss/y [:imm 0])
          (gen/move :boss/floor [:imm (- 224 8)])
          (gen/move :boss/flip [:imm 0x40])
          (gen/move :squirrel/spot [:imm 0])
          (sound/play (:fall sounds))
          (go-to :squirrel/arriving 0)))
      (is :squirrel/arriving
        (look-like :leap)
        (gen/add :boss/y [:imm 4])
        [:cmp [:imm ledge]]
        (gen/when-flag :carry
          (gen/move :boss/y [:imm ledge])
          (sound/play (:stomp sounds))
          (call settle)))
      (is :squirrel/sitting
        (look-like :stand)
        face
        (after
          [:lda :boss/throws]
          (gen/if-flag :zero
            (go-to :squirrel/crouching 26)
            (go-to :squirrel/winding-up 26))))
      (is :squirrel/winding-up
        (look-like :wind-up)
        (after
          [:dec :boss/throws]
          (call throw-nut)
          (go-to :squirrel/thrown 22)))
      (is :squirrel/thrown
        (look-like :throw)
        (after (go-to :squirrel/sitting 20)))
      (is :squirrel/crouching
        (look-like :crouch)
        (after (call set-off)))
      (is :squirrel/leaping
        (look-like :leap)
        (call fly)
        (gen/when-flag :zero (call settle)))
      (is :squirrel/knocked-off
        (look-like :dizzy 2)
        (call fly)
        (gen/when-flag :zero (go-to :squirrel/dizzy 150)))
      (is :squirrel/dizzy
        (look-like :dizzy 3)
        (after (call settle)))
      (is :squirrel/squashed
        (look-like :squashed)
        (after
          [:lda :boss/hits] [:cmp [:imm boss/hits-to-win]]
          (gen/if-flag :carry
            [(boss/no-nuts)
             (sound/play (:hurt sounds))
             (go-to :squirrel/fleeing 0)]
            (go-to :squirrel/crouching 20))))
      (is :squirrel/fleeing                        ; up, and out the way they came in
        (look-like :leap)
        [:lda :boss/y] [:sec] [:sbc [:imm 5]] [:sta :boss/y]
        (gen/when-flag :no-carry (gen/move :boss/state (state :squirrel/beaten))))
      [:label done]])))

(def draw
  (sub/sub
   :draw-squirrel
   "Draw him, if he's there."
   [[:lda :boss/state] [:cmp (state :squirrel/arriving)]
    (gen/when-flag :no-carry [:rts])
    [:cmp (state :squirrel/beaten)]
    (gen/when-flag :no-carry (call boss/draw) (call boss/draw-nuts))]))

;; ---------------------------------------------------------------------------
;; Meeting him

(def ^:private touching
  (sub/sub
   :touching-squirrel
   "Is what's at :hit (16x16) touching him? The carry flag says. His tail, behind him, doesn't count. Uses A and X.
  Leaves the top of his head in :boss/left."
   (let [no (asm/genlabel "apart") done (asm/genlabel "touched")]
     [[:lda :boss/pose] [:sec] [:sbc [:imm (:squirrel boss/first-pose)]] [:tax]
      [:lda :squirrel-head :x] [:clc] [:adc :boss/y] [:sta :boss/left]      ; (not being drawn now: it's free)
      [:lda :boss/flip]                            ; 0 or 64
      (gen/when-flag :not-zero [:lda [:imm 10]])
      [:clc] [:adc :hit/x] [:sec] [:sbc (gen/whole :boss/x)]
      [:cmp [:imm 41]] [:bcs no]
      [:lda :boss/y] [:clc] [:adc [:imm 44]] [:cmp :hit/y] [:bcc no]        ; it's under him
      [:lda :hit/y] [:clc] [:adc [:imm 15]] [:cmp :boss/left]               ; its feet
      [:jmp done]
      [:label no] [:clc]
      [:label done]])))

(def ^:private meet-cap
  (boss/meet-cap :squirrel-meet-cap touching
    [:lda :boss/state] [:cmp (state :squirrel/leaping)]
    (gen/when-flag :no-carry
      (when-on-ledge
        [(call set-off)
         (gen/move :boss/state (state :squirrel/knocked-off))]
        (go-to :squirrel/dizzy 150))
      (sound/play (:stomp sounds)))))

(def meet
  (sub/sub
   :meet-squirrel
   "What he and his acorns do to the mushroom in :player, and the other way round."
   [[:lda :boss/state]
    [:cmp (state :squirrel/sitting)] (gen/when-flag :no-carry [:rts])
    [:cmp (state :squirrel/squashed)] (gen/when-flag :carry [:rts])
    (boss/meeting {:touching touching :meet-cap meet-cap
                   :dizzy? [[:lda :boss/state] [:cmp (state :squirrel/dizzy)]]
                   :on-hit (go-to :squirrel/squashed 40)})]))
