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
            [shroomie.roofs :as roofs]
            [shroomie.sounds :refer [sounds]]
            [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(def pool
  "Acorns, enemies, springy fungus and keys. An enemy's :timer is how long it'll still be lying there squashed,
  0 if it isn't; :phase and :bob are for bees and bats (`update-foes`). On the second map, which is taller than
  the screen, :y-hi isn't 0 if it's out of reach, above or below (see cartridj.tall)."
  (objects/pool :thing 32 [:acorn :beetle :bee :fungus :key :bat]
                (array-map :x :u8 :x-hi :u8 :y :u8 :y-hi :u8 :dir :u8 :timer :u8 :phase :u8 :bob :u8)))

(def variables
  [[:found [:array 2 :u8] {:doc "Acorns collected: two decimal digits"}]
   [:world {:end :u16}]                    ; 16 less than the map's width
   (:variable pool)])

(def tables
  {:acorn-places (objects/placements pool forest/acorns)
   :foe-places (objects/placements pool forest/foes)
   :roofs-acorn-places (objects/placements pool roofs/acorns)
   :roofs-foe-places (objects/placements pool roofs/foes)
   :bee-wave [0 1 3 4 6 7 8 8 8 8 7 6 4 3 1 0]
   :bat-wave [0 2 6 12 19 26 30 32 32 30 26 19 12 6 2 0]})

(def ^:private thing-x (objects/field16 pool :x))

(def ^:private thing (partial objects/field pool))

(def ^:private thing-y (objects/field16 pool :y))

(defn- here "Run `body` if the thing in slot X is in reach." [& body]
  [(gen/with-operand :lda (thing :y-hi)) (gen/when-flag :zero body)])

;; ---------------------------------------------------------------------------
;; Putting them in the forest

(defn- lay-out [places]
  [(objects/clear pool)
   (gen/fill :thing/y-hi (:size pool) [:imm 0])
   (objects/spawn-all pool places)])

(defn scatter-acorns
  "All the acorns where the map has them, and none found. (And no enemies: `bring-foes-back`.)"
  []
  [(gen/fill :found 2 [:imm 0])
   (lay-out :acorn-places)])

(defn scatter-roofs-acorns "The fourth map's, and what's been found still is." []
  (lay-out :roofs-acorn-places))

(def bring-foes-back
  (sub/sub
   :bring-foes-back
   "Put every enemy where the map has it, and leave the acorns as they are."
   [(objects/each pool
      [:cmp [:imm (objects/type-id pool :acorn)]]
      (gen/when-flag :not-equal (objects/remove-it pool)))
    (for [field [:dir :timer :phase :bob]]
      (gen/fill (keyword "thing" (name field)) (:size pool) [:imm 0]))
    (gen/move16 :world/end [:imm (- forest/level-width 16)])
    (roofs/when-here (objects/spawn-all pool :roofs-foe-places)
                     (objects/spawn-all pool :foe-places))]))

;; ---------------------------------------------------------------------------
;; Meeting them

(def ^:private knock-out
  (sub/sub
   :knock-out
   "A cap, or a rolling mushroom, has hit the enemy in slot X."
   [(gen/with-operand :lda (thing :timer))
    (gen/when-flag :zero
      (gen/move (thing :timer) [:imm 24])
      (sound/play (:stomp sounds)))]))

(def meet-foe
  (sub/sub
   :meet-foe
   "The mushroom in :player is touching the enemy in slot X: squash it if he's rolling, or landing on it, or be hurt."
   [(gen/with-operand :lda (thing :timer))
    (gen/when-flag :zero                   ; (not squashed already)
      (mushroom/when-rolling (call knock-out) [:rts])
      (mushroom/when-landing-on (thing :y)
        [(gen/move (thing :timer) [:imm 24])
         (mushroom/throw-up (:stomp-speed mushroom/physics))
         (rt/when-held :a (gen/move16 :player/vy [:imm (gen/fixed (- (:jump-speed mushroom/physics)))]))
         (sound/play (:stomp sounds))]
        (call mushroom/be-hurt)))]))

(def ^:private bounce
  (sub/sub
   :bounce
   "The mushroom in :player is touching the springy fungus in slot X: landing on it throws him high."
   [(mushroom/when-landing-on (thing :y)
      [(gen/move (thing :timer) [:imm 16])
       (mushroom/throw-up (:spring-speed mushroom/physics))
       (sound/play (:spring sounds))]
      nil)]))

(defn- collect "Pick up the acorn in slot X." []
  [(objects/remove-it pool)
   (sound/play (:acorn sounds))
   (gen/inc-decimal :found 2)])

(def meet-things
  (sub/sub
   :meet-things
   "Collect the acorns the mushroom in :player is touching, squash the enemies he lands
  on, and be hurt by the others."
   [(objects/each pool
      (here
        (gen/when-close [mushroom/player-x (gen/whole :player/y)] [thing-x (thing :y)] 13
          (mushroom/mode= :player/mode :playing         ; (still)
            (objects/by-type pool
              {:acorn (collect)
               :beetle (call meet-foe)
               :bee (call meet-foe)
               :bat (call meet-foe)
               :fungus (call bounce)
               :key [(objects/remove-it pool) (sound/play (:join sounds)) (gen/move :hollow/door [:imm 1])]})))))]))

(def meet-cap
  (sub/sub
   :meet-cap
   "What the cap of the mushroom in :player touches as it flies (shroomie.cap): it
  squashes enemies and picks up acorns. It's only looked at every other frame, and the two of theirs by turns: it's
  not so fast that it could miss anything."
   [[:lda :rt/frame] [:eor :player/palette] [:lsr :a]
    (gen/when-flag :carry [:rts])
    (objects/each pool
      (here
        (gen/when-close [(gen/whole16 :player/cap-x) :player/cap-y] [thing-x (thing :y)] 13
          (objects/by-type pool
            {:acorn (collect)
             :beetle (call knock-out)
             :bee (call knock-out)
             :bat (call knock-out)}))))]))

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
       [[(gen/inc16 thing-x) (gen/compare16 thing-x :world/end) [:php] (gen/dec16 thing-x) [:plp]] (gen/when-flag :carry [:jmp blocked])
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
  bobbing (:bob is how far down that has them). So do bats, but they swoop. Each moves every other frame, half of them
  on the odd ones and half on the even, to share out the work. Squashed
  ones wait, or if they were flying, fall, and then they're gone."
   (let [squashed (fn [fall]
                    [(gen/with-operand :dec (thing :timer))
                     (gen/if-flag :zero (objects/remove-it pool) fall)])
         resting [:lda :rt/frame]
         my-turn [[:lda :rt/frame] [:eor :rt/slot] [:lsr :a]]
         flying (fn [wave]
                  [(gen/with-operand :lda (thing :timer))
                   (gen/if-flag :not-zero
                     (squashed (gen/add16 thing-y [:imm 3]))
                     [;; the height it would be without bobbing, and then with this frame's
                      (gen/with-operand :lda (thing :y)) [:sec] (gen/with-operand :sbc (thing :bob)) (gen/with-operand :sta (thing :y))
                      (gen/when-flag :no-carry (gen/with-operand :dec (thing :y-hi)))
                      resting (repeat 3 [:lsr :a]) [:and [:imm 15]] [:tay]
                      [:lda wave :y] (gen/with-operand :sta (thing :bob))
                      [:clc] (gen/with-operand :adc (thing :y)) (gen/with-operand :sta (thing :y))
                      (gen/when-flag :carry (gen/with-operand :inc (thing :y-hi)))
                      my-turn
                      (gen/when-flag :carry
                        (step-on)
                        (gen/with-operand :inc (thing :phase))
                        (gen/with-operand :lda (thing :phase)) [:cmp [:imm 48]]
                        (gen/when-flag :equal
                          (gen/move (thing :phase) [:imm 0])
                          turn-round))])])]
     [(objects/each pool
        (gen/with-operand :lda (thing :y-hi))
        (gen/when-flag :not-zero             ; out of reach: they wait there, and what's squashed is gone
          (gen/with-operand :lda (thing :timer))
          (gen/when-flag :not-zero
            (objects/by-type pool {:beetle (objects/remove-it pool) :bee (objects/remove-it pool) :bat (objects/remove-it pool)})))
        (here
          (objects/by-type pool
            {:beetle [(gen/with-operand :lda (thing :timer))
                      (gen/if-flag :not-zero
                        (squashed nil)
                        [my-turn
                         (gen/when-flag :carry walk)])]
             :fungus [(gen/with-operand :lda (thing :timer))
                      (gen/when-flag :not-zero (gen/with-operand :dec (thing :timer)))]
             :bee (flying :bee-wave)
             :bat (flying :bat-wave)})))])))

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
         still (fn [character]
                [(gen/move :draw/picture [:imm (pictures/picture character)])
                 (gen/move :draw/palette [:imm 2])
                 (gen/move :draw/flip [:imm 0])])
         bobbing (fn [character]
                   [(still character)
                    [:lda :rt/frame] (repeat 5 [:lsr :a])     ; its lowest bit is now the carry: up or down
                    (gen/with-operand :lda (thing :y))
                    [:sbc [:imm 0]]
                    [:sta :draw/y]
                    (call pictures/draw-picture)])]
     [(still :acorn)
      (gen/move :rt/sx [:imm 20])                       ; (inside the walls, in the hollow)
      [:lda :tall/fine] [:clc] [:adc [:imm 16]] [:sta :draw/y]     ; (this stays where it is)
      (call pictures/draw-picture)
      (rt/sprite-text 39 20 (for [i [0 1]] [[:lda [:+ :found i]]]) 2)
      (objects/each-rotating pool
        (here
         (rt/on-screen thing-x
          (objects/by-type pool
            {:acorn (bobbing :acorn)
             :key (bobbing :key)
             :beetle (foe :beetle :walk 3 3)
             :bee (foe :bee :fly 2 2)
             :bat (foe :bat :fly 3 1)
             :fungus [(gen/with-operand :lda (thing :timer))
                      (gen/if-flag :zero
                        [:lda [:imm (pictures/picture :fungus :ready 0)]]
                        [:lda [:imm (pictures/picture :fungus :sprung 0)]])
                      [:sta :draw/picture]
                      (gen/move :draw/palette [:imm 2])
                      (gen/move :draw/flip [:imm 0])
                      (gen/move :draw/y (thing :y))
                      (call pictures/draw-picture)]}))))])))
