(ns shroomie.raccoon
  "The raccoon between Shroomie and home.

  When the mushrooms reach his clearing the camera stops there, which keeps them in
  (they can't leave the screen), and he drops out of a tree. He throws a few bad acorns,
  gray ones, paws the ground, and charges to the other side; and again. A cap that hits him
  while he's standing makes him dizzy, and only then does it hurt to be landed on. (Any
  other time it's a bounce, and touching him is the end of you.) After three of those he
  runs away, and the camera's free.

  What he has in common with the squirrel is in shroomie.boss."
  (:require [cartridj.sound :as sound]
            [shroomie.art :as art]
            [shroomie.boss :as boss :refer [state go-to after]]
            [shroomie.forest :as forest]
            [shroomie.mushroom :as mushroom]
            [shroomie.sounds :refer [sounds]]
            [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(def ^:private ground (+ 16 (:y forest/start)))
(def ^:private top "Where he is when he's on the ground." (- ground 48))
(def ^:private left-end 4)
(def ^:private right-end 204)

(def pose {:stand 0 :wind-up 1 :throw 2 :run 3 :dizzy 5 :squashed 7})

(def draw
  (sub/sub
   :draw-raccoon
   "Draw him, if he's there."
   [[:lda :boss/state]
    (gen/when-flag :not-zero
      [:cmp (state :gone)]
      (gen/when-flag :not-equal (call boss/draw)))]))

;; ---------------------------------------------------------------------------
;; Beginning

(def put-back
  (sub/sub
   :raccoon-put-back
   "He's waiting, unhurt, and the sprites' last palette is the beetles'. For after the screen's drawn."
   [(boss/no-nuts)
    (gen/move :boss/state (state :waiting))
    (gen/move :boss/hits [:imm 0])
    (gen/move :boss/pose [:imm 0])
    (boss/colors (:beetle art/sprite-palettes))]))

(def ^:private drop-in
  "The camera's there: in he comes, and from now on this is where they start."
  [(gen/move :checkpoint [:imm 1])
   (boss/colors art/raccoon-palette)
   (gen/move :boss/state (state :landing))
   (gen/move :boss/timer [:imm 60])
   (gen/move16 :boss/x [:imm (gen/fixed right-end)])
   (gen/move :boss/y [:imm 0])
   (gen/move :boss/floor [:imm (- ground 8)])
   (gen/move :boss/flip [:imm 0x40])
   (gen/move :boss/throws [:imm 2])
   (sound/play (:fall sounds))])

;; ---------------------------------------------------------------------------
;; What he does

(defn- look-like
  "His picture, or the first of two that change every 2^`every` frames."
  ([p] (gen/move :boss/pose [:imm (pose p)]))
  ([p every]
   [[:lda :rt/frame] (repeat every [:lsr :a]) [:and [:imm 1]]
    [:clc] [:adc [:imm (pose p)]] [:sta :boss/pose]]))

(def ^:private throw-nut (boss/throw-nut :raccoon-throw-nut 146 -3))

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
     [(call boss/move-nuts)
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
          [:lda :boss/hits] [:cmp [:imm boss/hits-to-win]]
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

(def ^:private meet-cap
  (boss/meet-cap :raccoon-meet-cap touching
    [:lda :boss/state] [:cmp (state :charging)]
    (gen/when-flag :no-carry
      (sound/play (:stomp sounds))
      (go-to :dizzy 150))))

(def meet
  (sub/sub
   :meet-raccoon
   "What he and his acorns do to the mushroom in :player, and the other way round."
   [[:lda :boss/state]
    [:cmp (state :standing)] (gen/when-flag :no-carry [:rts])
    [:cmp (state :squashed)] (gen/when-flag :carry [:rts])
    (boss/meeting {:touching touching :meet-cap meet-cap
                   :dizzy? [[:lda :boss/state] [:cmp (state :dizzy)]]
                   :on-hit (go-to :squashed 40)})]))
