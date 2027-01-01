(ns shroomie.mushroom
  "A mushroom: how he moves, which picture shows it, and drawing him.

  All of this is about the one in :player, with the controller in :pad. The other is kept in
  :partner, and each frame they change places (`swap-players`), take a turn, and change back.
  What they do to each other is in shroomie.partner."
  (:require [cartridj.hardware :as hw]
            [cartridj.platformer :as platformer]
            [cartridj.runtime :as rt]
            [cartridj.sound :as sound]
            [shroomie.bricks :as bricks]
            [shroomie.pictures :as pictures]
            [shroomie.roofs :as roofs]
            [shroomie.sounds :refer [sounds]]
            [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

;; ---------------------------------------------------------------------------
;; How it feels

(def physics
  {:run-speed 1.5 :accel 0.11 :friction 0.16      ; pixels a frame (and per frame)
   :jump-speed 4.5 :gravity 0.18 :max-fall 4      ; a jump is about 3.5 blocks high
   :short-jump 1.5                                ; rising this fast at most, once A is let go
   :stomp-speed 3 :trampoline-speed 5.25          ; thrown up by an enemy, and by the other mushroom
   :hurt-speed 3.5
   :glide-speed 1                                 ; falling, with his cap open
   :roll-speed 2.75                               ; (the camera can do 3)
   :leap-speed 3.6                                ; up, out of a roll: lower than a jump, but it goes far
   :air-drag 0.04                                 ; on that speed, once his cap's open, till it's 2
   :punt-speed 3.5                                ; up, for the other mushroom, rolled into
   :spring-speed 6                                ; up, off springy fungus: about 6 blocks
   :bump-speed 2.5                                ; up, off the raccoon
   :cap-speed 4.5})                               ; up, off a cap in the air (shroomie.cap)

(def body
  "Shroomie, as cartridj.platformer wants a body described. He's a bit
  narrower than his cap."
  (merge {:x :player/x :y :player/y :vx :player/vx :vy :player/vy
          :wide? true :on-ground :player/on-ground
          :left 3 :right 12 :top 2 :height 16}
         (select-keys physics [:gravity :max-fall])))

;; ---------------------------------------------------------------------------
;; What we know about each

(def modes {0 :absent 1 :playing 2 :hurt 3 :away})

(def mode (into {} (map (fn [[n k]] [k [:imm n]])) modes))

(def caps "Where his cap is. See shroomie.cap." {0 :on 1 :out 2 :back})
(def cap (into {} (map (fn [[n k]] [k [:imm n]])) caps))

(def rolls {0 :no 1 :rolling 2 :leaping})
(def roll (into {} (map (fn [[n k]] [k [:imm n]])) rolls))

(def ^:private player-fields
  (array-map :x :u16.8 :y :u8.8 :vx :s8.8 :vy :s8.8
             :on-ground :bool
             :facing [:enum {0 :right 1 :left}]
             :pose :u8
             :landed :u8                   ; counts down after a landing, while he's squashed
             :mode [:enum modes]           ; hurt: falling off the screen. away: about to come back
             :timer :u8                    ; until he's back
             :safe :u8                     ; for this long nothing hurts him (and he blinks)
             :thrown :bool                 ; going up, but not from a jump of his own
             :gliding :bool                ; falling slowly, under his cap
             :cap [:enum caps]             ; thrown: on its way out, or back
             :cap-x :u16.8 :cap-y :u8 :cap-vx :s8.8
             :rolling [:enum rolls]        ; rolled up, or jumping out of it
             :roll-time :u8                ; until he stops
             :throwing :u8                 ; counts down through a throw
             :late :u8                     ; for this long he can still jump, having run off an edge
             :early :u8                    ; for this long he'll jump if he lands, A having been pressed
             :bounced :bool                ; off a cap, since he was last on the ground
             :palette :u8))

(def ^:private player-size 32)             ; bytes

(def variables
  [[:player player-fields {:doc "The mushroom whose turn it is: the first, except during the second's turn"}]
   [:partner player-fields {:doc "The other one"}]
   [:checkpoint :u8 {:doc "Where they start again: 0 the forest, 1 near the raccoon, and then the rooftops' (shroomie.roofs)"}]])

(def player-x (gen/whole16 :player/x))

(def partner-x (gen/whole16 :partner/x))

(defn when-rolling "Run `then` if the mushroom in :player is rolled up." [& then]
  [[:lda :player/rolling] [:cmp (roll :rolling)] (apply gen/when-flag :equal then)])

(def swap-players
  (sub/sub
   :swap-players
   "The two mushrooms change places, and their controllers with them. Uses A and X."
   [[:ldx [:imm (dec player-size)]]
    (gen/do-while :positive
      [:lda :player/x :x] [:pha]
      [:lda :partner/x :x] [:sta :player/x :x]
      [:pla] [:sta :partner/x :x]
      [:dex])
    (rt/swap-controllers)]))

(defn mode= "Run `then` if the mushroom in `who` is in mode `m`." [who m & then]
  [[:lda who] [:cmp (mode m)] (apply gen/when-flag :equal then)])

;; ---------------------------------------------------------------------------
;; His pictures

(def pose
  "Shroomie's pictures."
  (into {:stand (pictures/picture :mushroom :idle 0) :walk (pictures/picture :mushroom :walk 0)
         :glide (pictures/picture :mushroom :glide 0)
         :roll (pictures/picture :mushroom :roll 0)
         :wind-up (pictures/picture :mushroom :throw 0) :whip (pictures/picture :mushroom :throw 1)}
        (map-indexed (fn [i p] [p (pictures/picture :mushroom :jump i)])
                     [:crouch :spring :rise :float :fall :splat :rebound :settle])))

(def ^:private bareheaded
  "From a picture to the same one without his cap. (There are none of these for gliding, throwing or rolling.)"
  (- (pictures/picture :mushroom :bare 0) (pictures/picture :mushroom :idle 0)))

(def throw-frames "How long a throw takes." 18)
(def whip-frames "How much of that is after he's let go." 8)
(def splat-frames 16)
(def roll-frames "How long a roll lasts: about 5 blocks." 32)
(def ^:private kind-frames "How late, or early, A can be and still be a jump." 6)
(def ^:private soft-landing-frames 10)      ; down from a glide: not flat, just a wobble

(def pick-pose
  (sub/sub
   :pick-pose
   "Choose Shroomie's picture (:player/pose). Uses A and X."
   (let [chosen (asm/genlabel "chosen")
         walk (asm/genlabel "walk")
         up (asm/genlabel "up")
         throwing (asm/genlabel "throwing")
         show (fn [p] [[:lda [:imm (pose p)]] [:jmp chosen]])]
     [(mode= :player/mode :hurt (show :splat))
      (when-rolling
        (gen/move :player/landed [:imm 0])
        [:lda :player/roll-time] (repeat 2 [:lsr :a]) [:and [:imm 3]] [:eor [:imm 3]]     ; (it counts down)
        [:clc] [:adc [:imm (pose :roll)]]
        [:jmp throwing])
      [:lda :player/throwing]
      (gen/when-flag :not-zero
        [:cmp [:imm (inc whip-frames)]]
        (gen/if-flag :carry
          [:lda [:imm (pose :wind-up)]]
          [:lda [:imm (pose :whip)]])
        [:jmp throwing])
      [:lda :player/on-ground]
      (gen/when-flag :zero
        ;; in the air: stretched when he's going fast, round at the top.
        ;; (The speed's whole part, with its sign bit flipped, so that
        ;; going up fast is the smallest number)
        [:lda :player/gliding]
        (gen/when-flag :not-zero
          (gen/move :player/landed [:imm soft-landing-frames])
          [:lda :rt/frame] (repeat 3 [:lsr :a]) [:and [:imm 3]]   ; swinging: 8 frames each
          [:clc] [:adc [:imm (pose :glide)]]
          [:jmp chosen])
        (gen/move :player/landed [:imm splat-frames])
        [:lda (gen/hi :player/vy)] [:eor [:imm 0x80]]
        (for [[below p] [[-3 :spring] [-1 :rise] [1 :float]]]
          [[:cmp [:imm (+ 0x80 below)]]
           (gen/when-flag :no-carry (show p))])
        (show :fall))

      ;; just landed: flat, then too tall, then a little squashed
      [:lda :player/landed]
      (gen/when-flag :not-zero
        [:dec :player/landed]
        [:cmp [:imm 11]]
        (gen/when-flag :carry (show :splat))
        [:lda (gen/lo :player/vx)] [:ora (gen/hi :player/vx)]
        (gen/when-flag :not-zero             ; off already
          (gen/move :player/landed [:imm 0])
          [:jmp walk])
        [:lda :player/landed]
        [:cmp [:imm 5]]
        (gen/when-flag :carry (show :rebound))
        (show :settle))

      [:lda (gen/lo :player/vx)] [:ora (gen/hi :player/vx)]
      [:bne walk]
      [:lda :pad/held] [:and [:imm (hw/buttons :down)]]
      [:beq up]
      (show :crouch)
      [:label up]
      [:lda :rt/frame] (repeat 4 [:lsr :a]) [:and [:imm 3]]     ; breathing: 16 frames each
      [:clc] [:adc [:imm (pose :stand)]]
      [:jmp chosen]
      [:label walk]
      [:lda :rt/frame] (repeat 2 [:lsr :a]) [:and [:imm 3]]     ; 4 frames each
      [:clc] [:adc [:imm (pose :walk)]]
      [:label chosen]
      [:ldx :player/cap]
      (gen/when-flag :not-zero [:clc] [:adc [:imm bareheaded]])
      [:label throwing]
      [:sta :player/pose]])))

(def draw-shroomie
  (sub/sub
   :draw-shroomie
   "Draw the mushroom in :player at :rt/sx across the screen."
   [(gen/move :draw/picture :player/pose)
    (gen/move :draw/palette :player/palette)
    (gen/move :draw/y (gen/whole :player/y))
    [:lda :player/facing]
    (gen/when-flag :not-zero [:lda [:imm 0x40]])
    [:sta :draw/flip]
    (call pictures/draw-picture)]))

(def draw-player
  (sub/sub
   :draw-player
   "Draw the mushroom in :player where he is, if he's there to be seen."
   (let [no (asm/genlabel "unseen")
         yes (asm/genlabel "seen")]
     [[:lda :player/mode]
      [:cmp (mode :playing)] [:beq yes]
      [:cmp (mode :hurt)] [:bne no]
      [:label yes]
      [:lda :player/safe] [:and [:imm 4]] [:bne no]           ; blinking
      (rt/on-screen player-x (call draw-shroomie))
      [:label no]])))

;; ---------------------------------------------------------------------------
;; Moving

(def put-one
  (sub/sub
   :put-one
   "Put the mushroom in :player at the start, standing still with his cap on. Uses A and X."
   [(gen/move :player/x [:imm 0])
    (gen/move (gen/lo :player/y) [:imm 0])
    [:ldx :checkpoint]
    [:lda :start-x :x] [:sta (gen/lo player-x)]
    [:lda :start-x-hi :x] [:sta (gen/hi player-x)]
    [:lda :start-y :x] [:sta (gen/whole :player/y)]
    (gen/move16 :player/vx [:imm 0])
    (gen/move16 :player/vy [:imm 0])
    [:lda [:imm 0]]
    (for [field [:facing :landed :timer :thrown :cap :throwing :rolling :late :early :bounced]]
      [:sta (keyword "player" (name field))])
    (gen/move :player/on-ground [:imm 1])
    (gen/move :player/safe [:imm 60])]))

(def put-at-start
  (sub/sub
   :put-at-start
   "Put both mushrooms where the map has them (or at the checkpoint), standing still, the second a little
  behind. One who was hurt or away is back; one who's absent stays so."
   [(call swap-players)
    (call put-one)
    (gen/subtract (gen/lo player-x) [:imm 12])
    (gen/move :player/palette [:imm 1])
    [:lda :player/mode]
    (gen/when-flag :not-zero (gen/move :player/mode (mode :playing)))
    (call swap-players)
    (call put-one)
    (gen/move :player/palette [:imm 0])
    (gen/move :player/mode (mode :playing))]))

(def ^:private glide
  "Holding A while he falls opens his cap, and he comes down at :glide-speed, until A's let
  go or he lands. (The speed's set to just less than that: move-body adds gravity's part.) But not
  if he's just about to land, and A was for jumping as he does: see :early."
  (let [{:keys [glide-speed gravity]} physics
        no (asm/genlabel "not-gliding")
        done (asm/genlabel "glided")]
    [[:lda :player/early]
     (gen/when-flag :not-zero
       (rt/probe player-x 8 (gen/whole :player/y) 32)
       (rt/on-kinds rt/landable [[:jmp no]]))
     [:lda :player/on-ground] [:bne no]
     (when-rolling [:jmp no])
     [:lda :player/cap] [:ora :player/throwing] [:bne no]
     [:lda :pad/held] [:and [:imm (hw/buttons :a)]] [:beq no]
     [:lda (gen/hi :player/vy)] [:bmi no]             ; still going up
     (gen/compare16 :player/vy [:imm (gen/fixed glide-speed)]) [:bcc no]
     [:lda :player/gliding]
     (gen/when-flag :zero (sound/play (:open sounds)))
     (gen/move :player/gliding [:imm 1])
     (gen/move16 :player/vy [:imm (- (gen/fixed glide-speed) (gen/fixed gravity))])
     [:jmp done]
     [:label no]
     (gen/move :player/gliding [:imm 0])
     [:label done]]))

(defn- steer
  "Left or Right is held (`sign` is -1 or 1). He speeds up to a run; or if he's going faster
  than that, from a roll, he keeps it up in the air, and slows down on the ground."
  [sign]
  (let [{:keys [run-speed accel friction]} physics]
    [(gen/compare16-signed :player/vx [:imm (+ (gen/fixed (* sign run-speed)) (if (pos? sign) 1 0))])
     (gen/if-flag (if (pos? sign) :positive :negative)
       [[:lda :player/on-ground]
        (gen/when-flag :not-zero (platformer/slow-down :player/vx friction))]
       (platformer/speed-up :player/vx (* sign accel) (* sign run-speed)))
     (gen/move :player/facing [:imm (if (pos? sign) 0 1)])]))

(def ^:private start-roll
  "Off he goes, whichever way he's facing."
  [(gen/move :player/rolling (roll :rolling))
   (gen/move :player/roll-time [:imm roll-frames])
   [:lda :player/facing]
   (gen/if-flag :zero
     (gen/move16 :player/vx [:imm (gen/fixed (:roll-speed physics))])
     (gen/move16 :player/vx [:imm (gen/fixed (- (:roll-speed physics)))]))
   (sound/play (:roll sounds))])

(defn- spring-up
  "He jumps at `speed`, if he's on the ground or only just off it."
  [speed]
  [[:lda :player/on-ground] [:ora :player/late]
   (gen/when-flag :not-zero
     (gen/move16 :player/vy [:imm (gen/fixed (- speed))])
     [:lda [:imm 0]] [:sta :player/late] [:sta :player/early]
     (sound/play (:jump sounds)))])

(def ^:private press-a
  "A jumps. With Down, it's a roll, if he's on the ground and has his cap to roll up in. And in
  a roll it's a leap, which keeps the roll's speed; or if he's long since rolled off an edge, he unrolls.

  A jump can be a little late, or a little early: see :late and :early."
  (let [{:keys [jump-speed leap-speed]} physics
        done (asm/genlabel "pressed")
        jump (asm/genlabel "jump")]
    [(rt/when-pressed :a
      (when-rolling
        (gen/move :player/rolling (roll :leaping))
        (spring-up leap-speed)
        [:jmp done])
      [:lda :pad/held] [:and [:imm (hw/buttons :down)]] [:beq jump]
      [:lda :player/on-ground] [:beq jump]
      [:lda :player/cap] [:ora :player/throwing] [:bne jump]
      start-roll
      [:jmp done]
      [:label jump]
      (gen/move :player/early [:imm kind-frames])
      [:label done])
     [:lda :player/early]
     (gen/when-flag :not-zero
       [:dec :player/early]
       (spring-up jump-speed))]))

(def ^:private keep-rolling
  "Before he moves: a roll ends when its time's up, or if something's in the way (shroomie.bricks
  has broken what it can already)."
  (when-rolling
    [:dec :player/roll-time]
    (gen/when-flag :zero (gen/move :player/rolling (roll :no)))
    (let [stop (fn [dx] [(rt/probe player-x dx (gen/whole :player/y) 8)
                         [:cmp [:imm 1]]                 ; (solid)
                         (gen/when-flag :equal (gen/move16 :player/vx [:imm 0]))])]
      [[:lda :player/facing]
       (gen/if-flag :zero (stop 15) (stop 0))])
    [:lda (gen/lo :player/vx)] [:ora (gen/hi :player/vx)]
    (gen/when-flag :zero (gen/move :player/rolling (roll :no)))))

(def move-shroomie
  (sub/sub
   :move-shroomie
   "Left and Right run, A jumps, glides, and with Down, rolls; platformer/move-body does the rest."
   (let [{:keys [friction short-jump air-drag]} physics
         moving (asm/genlabel "moving")
         stop (fn [going c at]
                ;; at the side of the screen (or the map's end), going further: don't
                [[:lda (gen/hi :player/vx)]
                 (gen/when-flag going
                   (gen/compare16 player-x at)
                   (gen/when-flag c (gen/move16 :player/vx [:imm 0])))])]
     [(when-rolling [:jmp moving])            ; (there's no steering a roll)
      (rt/when-held :right (steer 1))
      (rt/when-held :left (steer -1))
      [:lda :player/rolling] [:bne moving]    ; nor does a leap need holding
      [:lda :pad/held]
      [:and [:imm (bit-or (hw/buttons :left) (hw/buttons :right))]]
      (gen/when-flag :zero
        (platformer/slow-down :player/vx friction))
      [:label moving]
      (stop :negative :no-carry :edge/left)
      (stop :positive :carry :edge/right)
      press-a
      (call bricks/smash)
      keep-rolling
      ;; letting go of A cuts a jump short, but not being thrown
      [:lda :pad/held]
      [:and [:imm (hw/buttons :a)]]
      [:ora :player/thrown]
      (gen/when-flag :zero
        (platformer/cut-jump body short-jump))
      glide
      [:lda :player/gliding]
      (gen/when-flag :not-zero
        [:lda :player/rolling]
        (gen/when-flag :not-zero
          ;; down to 2 pixels a frame: the whole part of his speed is -2 to 1 by then
          [:lda (gen/hi :player/vx)] [:clc] [:adc [:imm 2]] [:cmp [:imm 4]]
          (gen/when-flag :carry (platformer/slow-down :player/vx air-drag))))
      (platformer/move-body body)
      [:lda :player/late]
      (gen/when-flag :not-zero [:dec :player/late])
      [:lda :player/on-ground]
      (gen/when-flag :not-zero
        (gen/move :player/late [:imm kind-frames])
        (gen/move :player/thrown [:imm 0])
        (gen/move :player/bounced [:imm 0])
        [:lda :player/rolling] [:cmp (roll :leaping)]
        (gen/when-flag :equal (gen/move :player/rolling (roll :no))))
      ;; in a pit: below the bottom row of blocks. Or if he's going up, he's gone off the top, which is as high as he gets
      [:lda (gen/whole :player/y)]
      [:cmp [:imm 224]]
      (gen/when-flag :carry
        [:lda (gen/hi :player/vy)]
        (gen/if-flag :negative
          [(gen/move16 :player/y [:imm 0])
           (gen/move16 :player/vy [:imm 0])]
          [(sound/play (:fall sounds))
           (gen/move :player/timer [:imm 45])
           (gen/move :player/mode (mode :away))]))])))

;; ---------------------------------------------------------------------------
;; Landing on things

(defn throw-up "Send the mushroom in :player up at `speed`, having landed on something." [speed]
  [(gen/move16 :player/vy [:imm (gen/fixed (- speed))])
   (gen/move :player/late [:imm 0])
   (gen/move :player/thrown [:imm 1])])

(def be-hurt
  (sub/sub
   :be-hurt
   "Something has hurt the mushroom in :player, unless he's :safe: he falls off the screen. Uses A."
   [[:lda :player/safe]
    (gen/when-flag :zero
      (gen/move :player/mode (mode :hurt))
      (gen/move :player/rolling (roll :no))
      (gen/move16 :player/vy [:imm (gen/fixed (- (:hurt-speed physics)))])
      (sound/play (:hurt sounds)))]))

(defn when-landing-on
  "Run `then` if the mushroom in :player is coming down on something at height `y` that he's touching, otherwise `else`."
  [y then else]
  (let [no (asm/genlabel "not-on") done (asm/genlabel "landed-on")]
    [[:lda :player/on-ground] [:bne no]
     [:lda (gen/hi :player/vy)] [:bmi no]
     (gen/with-operand :lda y) [:sec] [:sbc (gen/whole :player/y)]
     [:bcc no]                             ; he's the lower
     [:cmp [:imm 5]] [:bcc no]
     then
     [:jmp done]
     [:label no]
     else
     [:label done]]))
