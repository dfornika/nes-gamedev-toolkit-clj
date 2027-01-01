(ns shroomie.camera
  "One camera for two mushrooms, and a sky that goes half as fast: or over the rooftops, with the moon in it, an eighth."
  (:require [cartridj.runtime :as rt]
            [shroomie.forest :as forest]
            [shroomie.mushroom :as mushroom]
            [shroomie.boss :as boss]
            [shroomie.roofs :as roofs]
            [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(def variables
  [[:far {:x :u16}]                        ; how far the sky has scrolled
   [:focus {:x :u16 :aim :u16 :by :u16}]   ; what the camera's on, and what it should be
   [:edge {:left :u16 :right :u16}]])      ; as far as the mushrooms can go: the screen's sides

(def look
  (sub/sub
   :look
   "Point the camera at the mushrooms, and the sky half as far along. With two playing
  it's on the place halfway between them. When one drops out or comes back that place
  jumps, so the camera goes there at 3 pixels a frame at most."
   (let [done (asm/genlabel "focused")
         move (asm/genlabel "focus")
         ;; go from a to b (the smaller first) by all of what's between them, or 3
         step (fn [b a change]
                [(gen/move16 :focus/by b)
                 (gen/sub16 :focus/by a)
                 (gen/compare16 :focus/by [:imm 3])
                 (gen/when-flag :carry (gen/move16 :focus/by [:imm 3]))
                 (change :focus/x :focus/by)])]
     [(mushroom/mode= :player/mode :playing
        (gen/move16 :focus/aim mushroom/player-x)
        (mushroom/mode= :partner/mode :playing
          (gen/add16 :focus/aim mushroom/partner-x)
          [:lsr [:+ :focus/aim 1]]
          [:ror :focus/aim])
        [:jmp move])
      (mushroom/mode= :partner/mode :playing
        (gen/move16 :focus/aim mushroom/partner-x)
        [:jmp move])
      [:jmp done]                            ; nobody to look at
      [:label move]
      ;; until the raccoon's gone it doesn't go past his clearing, and once he's there it stays
      [:lda :boss/state] [:cmp (boss/state :gone)]
      (gen/when-flag :not-equal
        [:lda :boss/state]
        (gen/if-flag :not-zero
          (gen/move16 :focus/aim [:imm forest/arena-focus])
          [(gen/compare16 :focus/aim [:imm forest/arena-focus])
           (gen/when-flag :carry (gen/move16 :focus/aim [:imm forest/arena-focus]))]))
      (gen/compare16 :focus/aim :focus/x)
      (gen/if-flag :carry
        (step :focus/aim :focus/x gen/add16)
        (step :focus/x :focus/aim gen/sub16))
      [:label done]
      (rt/follow (gen/wide :focus/x) 120 :forest)
      (gen/move16 :edge/left :camera/x)
      (gen/add16 :edge/left [:imm 3])
      (gen/move16 :edge/right :camera/x)
      (gen/add16 :edge/right [:imm 238])
      [:lda [:+ :camera/x 1]] [:lsr :a] [:sta [:+ :far/x 1]]
      [:lda :camera/x] [:ror :a] [:sta :far/x]
      (roofs/when-here (repeat 2 [[:lsr [:+ :far/x 1]] [:ror :far/x]]) nil)])))
