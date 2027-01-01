(ns shroomie.cap
  "B throws his cap, like a boomerang. He leans back, whips it off his head, and it spins
  away, slowing until it stops, and then faster and faster back to wherever he is by now.

  It squashes the enemies it touches, and picks up acorns. A wall turns it round, but on
  its way back nothing stops it, so he always gets it. Until then he's bareheaded
  (mushroom/pick-pose), and with no cap he can't glide.

  With Down, in the air, he throws it under his own feet and bounces off it (`hop`). He can also land on one
  that's flying, with A held (`bounce`): his or the other mushroom's. Once, either way, until he's been
  on the ground again.

  Like the rest of a mushroom, it's about the one in :player: see shroomie.mushroom."
  (:require [cartridj.hardware :as hw]
            [cartridj.platformer :as platformer]
            [cartridj.runtime :as rt]
            [cartridj.screen :as screen]
            [cartridj.sound :as sound]
            [shroomie.mushroom :as mushroom]
            [shroomie.pictures :as pictures]
            [shroomie.sounds :refer [sounds]]
            [shroomie.things :as things]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(def physics
  {:speed 4.5 :pull 0.15                   ; pixels a frame, and per frame: it gets about 4 blocks away
   :kick-speed 2                           ; from under his feet
   :top-speed 5})                          ; on the way back

(def cap-x (gen/whole16 :player/cap-x))

(defn- cap= "Run `then` if his cap is `where` (see mushroom/caps)." [where & then]
  [[:lda :player/cap] [:cmp (mushroom/cap where)] (apply gen/when-flag :equal then)])

(def ^:private turn-back
  [(gen/move16 :player/cap-vx [:imm 0])
   (gen/move :player/cap (mushroom/cap :back))])

(def ^:private let-go
  "The cap leaves his hand."
  [(gen/move :player/cap (mushroom/cap :out))
   (gen/move :player/cap-x [:imm 0])
   (gen/move16 cap-x mushroom/player-x)
   [:lda (gen/whole :player/y)] [:clc] [:adc [:imm 5]] [:sta :player/cap-y]
   [:lda :player/facing]
   (gen/if-flag :zero
     (gen/move16 :player/cap-vx [:imm (gen/fixed (:speed physics))])
     (gen/move16 :player/cap-vx [:imm (gen/fixed (- (:speed physics)))]))
   (sound/play (:throw sounds))])

(def ^:private off-it
  "Up he goes, off a cap."
  [(mushroom/throw-up (:cap-speed mushroom/physics))
   (gen/move :player/bounced [:imm 1])
   (sound/play (:spring sounds))])

(def ^:private hop
  (sub/sub
   :hop-off-cap
   "B was pressed: if he's in the air with his cap on, holding Down, he bounces off it. Leaves the carry set if he did."
   [[:clc]
    [:lda :pad/held] [:and [:imm (hw/buttons :down)]]
    (gen/when-flag :zero [:rts])
    [:lda :player/on-ground] [:ora :player/cap] [:ora :player/throwing] [:ora :player/bounced]
    (gen/when-flag :not-zero [:rts])
    (gen/move :player/gliding [:imm 0])
    (gen/move :player/cap-x [:imm 0])
    (gen/move16 cap-x mushroom/player-x)
    [:lda (gen/whole :player/y)] [:clc] [:adc [:imm 14]] [:sta :player/cap-y]
    (gen/move :player/cap (mushroom/cap :out))
    [:lda :player/facing]                  ; it's kicked away behind him
    (gen/if-flag :zero
      (gen/move16 :player/cap-vx [:imm (gen/fixed (- (:kick-speed physics)))])
      (gen/move16 :player/cap-vx [:imm (gen/fixed (:kick-speed physics))]))
    off-it
    [:sec]]))

(def throw-cap
  (sub/sub
   :throw-cap
   "B starts a throw, if he has his cap on. :player/throwing counts down through it: he
  leans back, lets go, and his arm's out for a moment after."
   [(rt/when-pressed :b
      [:lda :player/rolling] [:and [:imm 1]]         ; (he's wrapped up in it)
      (gen/when-flag :zero
        (call hop)
        (gen/when-flag :carry [:rts]))
      [:lda :player/rolling] [:and [:imm 1]]
      [:ora :player/cap] [:ora :player/throwing]
      (gen/when-flag :zero
        (gen/move :player/throwing [:imm mushroom/throw-frames])
        (gen/move :player/gliding [:imm 0])))
    [:lda :player/throwing]
    (gen/when-flag :not-zero
      [:dec :player/throwing]
      [:lda :player/throwing] [:cmp [:imm mushroom/whip-frames]]
      (gen/when-flag :equal let-go))]))

(defn- rise-or-fall
  "Bring the cap closer to his height: by a pixel, and 1/2^`shift` of what's between them."
  [shift]
  [[:lda (gen/whole :player/y)] [:sec] [:sbc :player/cap-y]
   (gen/when-flag :not-zero
     (gen/if-flag :carry
       [(repeat shift [:lsr :a])
        [:sec] [:adc :player/cap-y] [:sta :player/cap-y]]
       [[:eor [:imm 0xFF]] [:clc] [:adc [:imm 1]]
        (repeat shift [:lsr :a])
        [:sta :rt/temp2]
        [:lda :player/cap-y] [:clc] [:sbc :rt/temp2] [:sta :player/cap-y]]))])

(def bounce
  (sub/sub
   :bounce-off-cap
   "If the mushroom in :player comes down on a cap that's in the air, holding A, up he goes again. (For
  before `fly`, or he'd have caught it.)"
   (let [off (fn [whose & then]
               (let [[out x y] (map #(keyword whose %) ["cap" "cap-x" "cap-y"])]
                 [[:lda out]
                  (gen/when-flag :not-zero
                    (gen/when-close [mushroom/player-x (gen/whole :player/y)] [(gen/whole16 x) y] 13
                      (mushroom/when-landing-on y
                        [off-it
                         then
                         [:rts]]
                        nil)))]))]
     [[:lda :player/bounced] [:ora :player/rolling]
      (gen/when-flag :not-zero [:rts])
      [:lda :pad/held] [:and [:imm (hw/buttons :a)]]
      (gen/when-flag :zero [:rts])
      (off "player" turn-back)
      (off "partner")])))

(def fly
  (sub/sub
   :fly-cap
   "Move his cap, if it's off, and catch it if it's back."
   (let [{:keys [pull top-speed]} physics]
     [(cap= :out
        (gen/add-wide :player/cap-x :player/cap-vx)
        ;; off either end of the map? (off the left is a huge number)
        (gen/compare16 cap-x :world/end)
        (gen/when-flag :carry
          [:lda (gen/hi :player/cap-vx)]
          (gen/if-flag :negative
            (gen/move16 cap-x [:imm 0])
            [(gen/move16 cap-x :world/end) (gen/dec16 cap-x)])
          turn-back)
        (rt/probe cap-x 8 :player/cap-y 4)
        [:cmp [:imm (screen/kinds :solid)]]
        (gen/when-flag :equal turn-back)
        (platformer/slow-down :player/cap-vx pull)
        [:lda (gen/lo :player/cap-vx)] [:ora (gen/hi :player/cap-vx)]
        (gen/when-flag :zero turn-back)
        (call things/meet-cap))
      (cap= :back
        (gen/compare16 mushroom/player-x cap-x)
        (gen/if-flag :carry
          (platformer/speed-up :player/cap-vx pull top-speed)
          (platformer/speed-up :player/cap-vx (- pull) (- top-speed)))
        (gen/add-wide :player/cap-x :player/cap-vx)
        (rise-or-fall 3)
        (gen/when-close [mushroom/player-x :player/cap-y] [cap-x :player/cap-y] 8
          ;; right over or under him: stay there, and hurry
          (gen/move16 cap-x mushroom/player-x)
          (rise-or-fall 1)
          (gen/when-close [mushroom/player-x (gen/whole :player/y)] [cap-x :player/cap-y] 8
            (gen/move :player/cap (mushroom/cap :on))
            (sound/play (:catch sounds))))
        (call things/meet-cap))])))

(def draw
  (sub/sub
   :draw-cap
   "Draw his cap, spinning, if it's off and he's still here."
   [[:lda :player/cap]
    (gen/when-flag :not-zero
      [:lda :player/mode] [:cmp (mushroom/mode :away)]
      (gen/when-flag :not-equal
        (rt/on-screen cap-x
          [:lda :rt/frame] (repeat 2 [:lsr :a]) [:and [:imm 3]]      ; 4 frames each
          [:clc] [:adc [:imm (pictures/picture :mushroom :spin 0)]]
          [:sta :draw/picture]
          (gen/move :draw/palette :player/palette)
          (gen/move :draw/y :player/cap-y)
          (gen/move :draw/flip [:imm 0])
          (call pictures/draw-picture))))]))
