(ns shroomie.mushroom
  "A mushroom: how he moves, which picture shows it, and drawing him.

  All of this is about the one in :player, with the controller in :pad. The other is kept in
  :partner, and each frame they change places (`swap-players`), take a turn, and change back.
  What they do to each other is in shroomie.partner."
  (:require [cartridj.hardware :as hw]
            [cartridj.platformer :as platformer]
            [cartridj.runtime :as rt]
            [cartridj.sound :as sound]
            [shroomie.forest :as forest]
            [shroomie.pictures :as pictures]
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
   :glide-speed 1})                               ; falling, with his cap open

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
             :throwing :u8                 ; counts down through a throw
             :palette :u8))

(def ^:private player-size 27)             ; bytes

(def variables
  [[:player player-fields {:doc "The mushroom whose turn it is: the first, except during the second's turn"}]
   [:partner player-fields {:doc "The other one"}]
   [:checkpoint :bool {:doc "They've got as far as the raccoon, and start again near him"}]])

(def player-x (gen/whole16 :player/x))

(def partner-x (gen/whole16 :partner/x))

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
         :wind-up (pictures/picture :mushroom :throw 0) :whip (pictures/picture :mushroom :throw 1)}
        (map-indexed (fn [i p] [p (pictures/picture :mushroom :jump i)])
                     [:crouch :spring :rise :float :fall :splat :rebound :settle])))

(def ^:private bareheaded
  "From a picture to the same one without his cap. (There are none of these for gliding, or throwing.)"
  (- (pictures/picture :mushroom :bare 0) (pictures/picture :mushroom :idle 0)))

(def throw-frames "How long a throw takes." 18)
(def whip-frames "How much of that is after he's let go." 8)
(def splat-frames 16)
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

(def put-at-start
  (sub/sub
   :put-at-start
   "Put both mushrooms where the map has them (or at the checkpoint), standing still, the second a little
  behind. One who was hurt or away is back; one who's absent stays so."
   (let [put (sub/sub
              :put-one
              "Put the mushroom in :player at the start. Uses A."
              [(gen/move :player/x [:imm 0])
               [:lda :checkpoint]
               (gen/if-flag :zero
                 (gen/move16 player-x [:imm (:x forest/start)])
                 (gen/move16 player-x [:imm (:x forest/checkpoint)]))
               (gen/move16 :player/y [:imm (gen/fixed (:y forest/start))])
               (gen/move16 :player/vx [:imm 0])
               (gen/move16 :player/vy [:imm 0])
               [:lda [:imm 0]]
               [:sta :player/facing] [:sta :player/landed] [:sta :player/timer] [:sta :player/thrown]
               [:sta :player/cap] [:sta :player/throwing]
               (gen/move :player/on-ground [:imm 1])
               (gen/move :player/safe [:imm 60])])]
     [(call swap-players)
      (call put)
      (gen/subtract (gen/lo player-x) [:imm 12])
      (gen/move :player/palette [:imm 1])
      [:lda :player/mode]
      (gen/when-flag :not-zero (gen/move :player/mode (mode :playing)))
      (call swap-players)
      (call put)
      (gen/move :player/palette [:imm 0])
      (gen/move :player/mode (mode :playing))])))

(def ^:private glide
  "Holding A while he falls opens his cap, and he comes down at :glide-speed, until A's let
  go or he lands. (The speed's set to just less than that: move-body adds gravity's part.)"
  (let [{:keys [glide-speed gravity]} physics
        no (asm/genlabel "not-gliding")
        done (asm/genlabel "glided")]
    [[:lda :player/on-ground] [:bne no]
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

(def move-shroomie
  (sub/sub
   :move-shroomie
   "Left and Right run, A jumps, and glides; platformer/move-body does the rest."
   (let [{:keys [run-speed accel friction jump-speed short-jump]} physics
         stop (fn [going c at]
                ;; at the side of the screen (or the map's end), going further: don't
                [[:lda (gen/hi :player/vx)]
                 (gen/when-flag going
                   (gen/compare16 player-x at)
                   (gen/when-flag c (gen/move16 :player/vx [:imm 0])))])]
     [(rt/when-held :right
        (platformer/speed-up :player/vx accel run-speed)
        (gen/move :player/facing [:imm 0]))
      (rt/when-held :left
        (platformer/speed-up :player/vx (- accel) (- run-speed))
        (gen/move :player/facing [:imm 1]))
      [:lda :pad/held]
      [:and [:imm (bit-or (hw/buttons :left) (hw/buttons :right))]]
      (gen/when-flag :zero
        (platformer/slow-down :player/vx friction))
      (stop :negative :no-carry :edge/left)
      (stop :positive :carry :edge/right)
      (rt/when-pressed :a
        (platformer/jump body jump-speed
          (sound/play (:jump sounds))))
      ;; letting go of A cuts a jump short, but not being thrown
      [:lda :pad/held]
      [:and [:imm (hw/buttons :a)]]
      [:ora :player/thrown]
      (gen/when-flag :zero
        (platformer/cut-jump body short-jump))
      glide
      (platformer/move-body body)
      [:lda :player/on-ground]
      (gen/when-flag :not-zero (gen/move :player/thrown [:imm 0]))
      ;; in a pit: below the bottom row of blocks
      [:lda (gen/whole :player/y)]
      [:cmp [:imm 224]]
      (gen/when-flag :carry
        (sound/play (:fall sounds))
        (gen/move :player/timer [:imm 45])
        (gen/move :player/mode (mode :away)))])))

;; ---------------------------------------------------------------------------
;; Landing on things

(defn throw-up "Send the mushroom in :player up at `speed`, having landed on something." [speed]
  [(gen/move16 :player/vy [:imm (gen/fixed (- speed))])
   (gen/move :player/thrown [:imm 1])])

(def be-hurt
  (sub/sub
   :be-hurt
   "Something has hurt the mushroom in :player, unless he's :safe: he falls off the screen. Uses A."
   [[:lda :player/safe]
    (gen/when-flag :zero
      (gen/move :player/mode (mode :hurt))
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
