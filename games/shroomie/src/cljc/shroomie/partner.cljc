(ns shroomie.partner
  "What the two mushrooms do for each other: bounce, and be somewhere to come back to."
  (:require [cartridj.runtime :as rt]
            [cartridj.sound :as sound]
            [shroomie.mushroom :as mushroom]
            [shroomie.sounds :refer [sounds]]
            [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(def ^:private punt
  "Rolled into: off the other goes, as fast as this one's rolling, and up."
  [(gen/move16 :partner/vx :player/vx)
   (gen/move16 :partner/vy [:imm (gen/fixed (- (:punt-speed mushroom/physics)))])
   (gen/move :partner/on-ground [:imm 0])
   (gen/move :partner/thrown [:imm 1])
   (gen/move :partner/late [:imm 0])
   (gen/move :partner/rolling (mushroom/roll :leaping))
   (sound/play (:throw sounds))])

(def meet-partner
  (sub/sub
   :meet-partner
   "Landing on the other mushroom squashes him for a moment, and throws this one high.
  Not while this one's blinking: he comes back right above the other. And not if
  the other's falling faster, as when this one's gliding: they're moving apart.
  Rolling into him sends him flying."
   [[:lda :player/safe]
    (gen/when-flag :zero
      (mushroom/mode= :partner/mode :playing
        (gen/when-close [mushroom/player-x (gen/whole :player/y)] [mushroom/partner-x (gen/whole :partner/y)] 13
          (mushroom/when-landing-on (gen/whole :partner/y)
            [(gen/compare16-signed :partner/vy :player/vy)
             (gen/when-flag :negative
               (mushroom/throw-up (:trampoline-speed mushroom/physics))
               (gen/move :partner/landed [:imm mushroom/splat-frames])
               (sound/play (:jump sounds)))]
            (mushroom/when-rolling
              [:lda :partner/on-ground]
              (gen/when-flag :not-zero punt))))))]))

(def come-back
  (sub/sub
   :come-back
   "The mushroom in :player has been away long enough. If the other is playing, drop in
  where he is. If there's no other, or he's away too, they both go back to the
  start, keeping the acorns."
   (let [done (asm/genlabel "back")]
     [(mushroom/mode= :partner/mode :playing
        (gen/move :player/x [:imm 0])
        (gen/move16 mushroom/player-x mushroom/partner-x)
        (gen/move16 :player/y [:imm (gen/fixed 8)])
        (gen/move16 :player/vx [:imm 0])
        (gen/move16 :player/vy [:imm 0])
        (gen/move :player/thrown [:imm 0])
        (gen/move :player/late [:imm 0])
        (gen/move :player/early [:imm 0])
        (gen/move :player/cap (mushroom/cap :on))
        (gen/move :player/throwing [:imm 0])
        (gen/move :player/rolling (mushroom/roll :no))
        (gen/move :player/safe [:imm 120])
        (gen/move :player/mode (mushroom/mode :playing))
        [:jmp done])
      (mushroom/mode= :partner/mode :hurt             ; wait and see
        (gen/move :player/timer [:imm 1])
        [:jmp done])
      ;; (the camera is too far away to scroll there: the level is drawn afresh)
      (rt/restart)
      [:label done]])))
