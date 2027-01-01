(ns shroomie.things
  "What's lying, walking and flying about in the forest: acorns and enemies. They move,
  meet the mushroom in :player, and are drawn."
  (:require [cartridj.objects :as objects]
            [cartridj.runtime :as rt]
            [cartridj.screen :as screen]
            [cartridj.sound :as sound]
            [shroomie.forest :as forest]
            [shroomie.mushroom :as mushroom]
            [shroomie.pictures :as pictures]
            [shroomie.sounds :refer [sounds]]
            [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(def pool
  "Acorns and enemies. An enemy's :timer is how long it'll still be lying there squashed,
  0 if it isn't; :phase and :home are for bees (`update-foes`)."
  (objects/pool :thing 24 [:acorn :beetle :bee]
                (array-map :x :u8 :x-hi :u8 :y :u8 :dir :u8 :timer :u8 :phase :u8 :home :u8)))

(def variables
  [[:acorns-left :u8]
   [:found [:array 2 :u8] {:doc "Acorns collected: two decimal digits"}]
   (:variable pool)])

(def tables
  {:acorn-places (objects/placements pool forest/acorns)
   :foe-places (objects/placements pool forest/foes)
   :bee-wave [0 1 3 4 6 7 8 8 8 8 7 6 4 3 1 0]})

(def ^:private thing-x (objects/field16 pool :x))

(def ^:private thing (partial objects/field pool))

;; ---------------------------------------------------------------------------
;; Putting them in the forest

(def scatter-acorns
  "All the acorns where the map has them, and none found. (And no enemies: `bring-foes-back`.)"
  [(gen/fill :found 2 [:imm 0])
   (gen/move :acorns-left [:imm (count forest/acorns)])
   (objects/clear pool)
   (objects/spawn-all pool :acorn-places)])

(def bring-foes-back
  (sub/sub
   :bring-foes-back
   "Put every enemy where the map has it, and leave the acorns as they are."
   [(objects/each pool
      [:cmp [:imm (objects/type-id pool :acorn)]]
      (gen/when-flag :not-equal (objects/remove-it pool)))
    (for [field [:dir :timer :phase :home]]
      (gen/fill (keyword "thing" (name field)) (:size pool) [:imm 0]))
    (objects/spawn-all pool :foe-places)]))

;; ---------------------------------------------------------------------------
;; Meeting them

(def meet-foe
  (sub/sub
   :meet-foe
   "The mushroom in :player is touching the enemy in slot X: squash it if he's landing on it, or be hurt."
   [(gen/with-operand :lda (thing :timer))
    (gen/when-flag :zero                   ; (not squashed already)
      (mushroom/when-landing-on (thing :y)
        [(gen/move (thing :timer) [:imm 24])
         (mushroom/throw-up (:stomp-speed mushroom/physics))
         (rt/when-held :a (gen/move16 :player/vy [:imm (gen/fixed (- (:jump-speed mushroom/physics)))]))
         (sound/play (:stomp sounds))]
        [[:lda :player/safe]
         (gen/when-flag :zero
           (gen/move :player/mode (mushroom/mode :hurt))
           (gen/move16 :player/vy [:imm (gen/fixed (- (:hurt-speed mushroom/physics)))])
           (sound/play (:hurt sounds)))]))]))

(defn- collect "Pick up the acorn in slot X." []
  [(objects/remove-it pool)
   (sound/play (:acorn sounds))
   (gen/inc-decimal :found 2)
   [:dec :acorns-left]
   (gen/when-flag :zero (rt/transition :won))])

(def meet-things
  (sub/sub
   :meet-things
   "Collect the acorns the mushroom in :player is touching, squash the enemies he lands
  on, and be hurt by the others."
   [(objects/each pool
      (mushroom/mode= :player/mode :playing           ; (still)
        (gen/when-close [mushroom/player-x (gen/whole :player/y)] [thing-x (thing :y)] 13
          (objects/by-type pool
            {:acorn (collect)
             :beetle (call meet-foe)
             :bee (call meet-foe)}))))]))

(def ^:private knock-out
  (sub/sub
   :knock-out
   "A cap has hit the enemy in slot X."
   [(gen/with-operand :lda (thing :timer))
    (gen/when-flag :zero
      (gen/move (thing :timer) [:imm 24])
      (sound/play (:stomp sounds)))]))

(def meet-cap
  (sub/sub
   :meet-cap
   "What the cap of the mushroom in :player touches as it flies (shroomie.cap): it
  squashes enemies and picks up acorns."
   [(objects/each pool
      (gen/when-close [(gen/whole16 :player/cap-x) :player/cap-y] [thing-x (thing :y)] 13
        (objects/by-type pool
          {:acorn (collect)
           :beetle (call knock-out)
           :bee (call knock-out)})))]))

;; ---------------------------------------------------------------------------
;; What the enemies do

(def ^:private turn-round [(gen/with-operand :lda (thing :dir)) [:eor [:imm 1]] (gen/with-operand :sta (thing :dir))])

(defn- step-on []
  [(gen/with-operand :lda (thing :dir))
   (gen/if-flag :zero (gen/inc16 thing-x) (gen/dec16 thing-x))])

(def ^:private walk
  "A beetle's step: on, unless there's a wall there, or no ground, or the map ends."
  (let [blocked (asm/genlabel "blocked")
        on (asm/genlabel "on")
        done (asm/genlabel "walked")
        ahead (fn [side foot]
                [(rt/probe thing-x side (thing :y) 8)
                 [:cmp [:imm (screen/kinds :solid)]] (gen/when-flag :equal [:jmp blocked])
                 (rt/probe thing-x foot (thing :y) 16)
                 (rt/on-kinds rt/landable [[:jmp on]])
                 [:jmp blocked]])]
    [(gen/with-operand :lda (thing :dir))
     (gen/if-flag :zero
       [(gen/compare16 thing-x [:imm (- forest/level-width 17)]) (gen/when-flag :carry [:jmp blocked])
        (ahead 16 12)]
       [(gen/with-operand :lda (gen/lo thing-x)) (gen/with-operand :ora (gen/hi thing-x)) (gen/when-flag :equal [:jmp blocked])
        (ahead -1 3)])
     [:label blocked]
     turn-round
     [:jmp done]
     [:label on]
     (step-on)
     [:label done]]))

(def update-foes
  (sub/sub
   :update-foes
   "Beetles walk to and fro on whatever they're on. Bees fly to and fro for 48 pixels,
  bobbing (:home is the height they began at). Each moves every other frame. Squashed
  ones wait, or if they were flying, fall, and then they're gone."
   (let [squashed (fn [fall]
                    [(gen/with-operand :dec (thing :timer))
                     (gen/if-flag :zero (objects/remove-it pool) fall)])
         resting [:lda :rt/frame]]
     [(objects/each pool
        (objects/by-type pool
          {:beetle [(gen/with-operand :lda (thing :timer))
                    (gen/if-flag :not-zero
                      (squashed nil)
                      [resting [:lsr :a]
                       (gen/when-flag :carry walk)])]
           :bee [(gen/with-operand :lda (thing :timer))
                 (gen/if-flag :not-zero
                   (squashed (gen/add (thing :y) [:imm 3]))
                   [(gen/with-operand :lda (thing :home))
                    (gen/when-flag :zero (gen/move (thing :home) (thing :y)))
                    resting (repeat 3 [:lsr :a]) [:and [:imm 15]] [:tay]
                    [:lda :bee-wave :y] [:clc]
                    (gen/with-operand :adc (thing :home)) (gen/with-operand :sta (thing :y))
                    resting [:lsr :a]
                    (gen/when-flag :carry
                      (step-on)
                      (gen/with-operand :inc (thing :phase))
                      (gen/with-operand :lda (thing :phase)) [:cmp [:imm 48]]
                      (gen/when-flag :equal
                        (gen/move (thing :phase) [:imm 0])
                        turn-round))])]}))])))

;; ---------------------------------------------------------------------------
;; Drawing

(def draw-things
  (sub/sub
   :draw-things
   "What's on the screen: acorns, bobbing up and down a pixel, and enemies. Then how many acorns there've been."
   (let [foe (fn [character walking every palette]
               [(gen/with-operand :lda (thing :timer))
                (gen/if-flag :not-zero
                  [:lda [:imm (pictures/picture character :squashed 0)]]
                  [[:lda :rt/frame] (repeat every [:lsr :a]) [:and [:imm 1]]
                   [:clc] [:adc [:imm (pictures/picture character walking 0)]]])
                [:sta :draw/picture]
                (gen/move :draw/palette [:imm palette])
                (gen/with-operand :lda (thing :dir))
                (gen/when-flag :not-zero [:lda [:imm 0x40]])
                [:sta :draw/flip]
                (gen/move :draw/y (thing :y))
                (call pictures/draw-picture)])
         acorn [(gen/move :draw/picture [:imm (pictures/picture :acorn)])
                (gen/move :draw/palette [:imm 2])
                (gen/move :draw/flip [:imm 0])]]
     [acorn
      (gen/move :rt/sx [:imm 12])
      (gen/move :draw/y [:imm 12])
      (call pictures/draw-picture)
      (rt/sprite-text 31 16 (for [i [0 1]] [[:lda [:+ :found i]]]) 2)
      (objects/each-rotating pool
        (rt/on-screen thing-x
          (objects/by-type pool
            {:acorn [acorn
                     [:lda :rt/frame] (repeat 5 [:lsr :a])     ; its lowest bit is now the carry: up or down
                     (gen/with-operand :lda (thing :y))
                     [:sbc [:imm 0]]
                     [:sta :draw/y]
                     (call pictures/draw-picture)]
             :beetle (foe :beetle :walk 3 3)
             :bee (foe :bee :fly 2 2)})))])))
