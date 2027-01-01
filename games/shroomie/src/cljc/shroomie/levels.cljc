(ns shroomie.levels
  "Choosing where to begin, for trying things out. It's only in the development cartridge
  (`clojure -T:build dev-rom`, or (shroomie.core/build {:dev true})): there the title goes to this
  screen, and Select comes back to it from anywhere on a map.

  Up, Down or Select chooses, Start or A begins, and B goes back to the title."
  (:require [cartridj.hardware :as hw]
            [cartridj.runtime :as rt]
            [cartridj.sound :as sound]
            [shroomie.boss :as boss]
            [shroomie.chase :as chase]
            [shroomie.climb :as climb]
            [shroomie.forest :as forest]
            [shroomie.menu :as menu]
            [shroomie.pictures :as pictures]
            [shroomie.raccoon :as raccoon]
            [shroomie.roofs :as roofs]
            [shroomie.sounds :refer [sounds]]
            [shroomie.things :as things]
            [shroomie.title :as title]
            [shroomie.words :as words]
            [zeropage.gen :as gen]
            [zeropage.sub :refer [call]]))

(def places
  "Everywhere there is to begin: [what it says, the state, which part of it]. They come from the maps, so a
  new room or a later start in the tree is here too."
  (vec (concat
        [["1 FOREST" :playing 0] ["  RACCOON" :playing 1]]
        (for [i (range (count forest/climb-starts))]
          [(if (zero? i) "2 TREE" (str "  PART " (inc i))) :climbing i])
        (for [i (range (count forest/rooms))]
          [(cond (zero? i) "3 HOLLOW" (= i (dec (count forest/rooms))) "  BEDROOM" :else (str "  ROOM " (inc i))) :hollow i])
        (for [i (range (count roofs/starts))]
          [(if (zero? i) "4 ROOFTOPS" (str "  PART " (inc i))) :roofs (+ roofs/here i)]))))

(def ^:private first-row 7)

(when (> (+ first-row (count places)) 22)
  (throw (ex-info (str "The level select has room for " (- 22 first-row) " places, and there are " (count places)) {})))

(def variables [[:levels {:choice :u8}]])           ; (it's kept, so the last one's the next one)

(def tables
  {:levels-part (mapv last places)
   :words-levels (words/table (into [[10 4 "LEVEL SELECT"]]
                                    (map-indexed (fn [i [text]] [6 (+ first-row i) text]) places)))})

(def ^:private picture
  "Only the words, on nothing. The background's last 64 bytes choose palettes: they're the sky's, whose first
  color shows up well."
  [(title/show-game)
   (rt/clear-background)
   [:lda [:imm 0x23]] [:sta :ppuaddr] [:lda [:imm 0xC0]] [:sta :ppuaddr]
   [:lda [:imm 0xFF]]
   (gen/times 64 [:sta :ppudata])
   (words/write :words-levels)])

(defn- first-of "The number of the first place in this state." [state]
  (first (keep-indexed (fn [i [_ s]] (when (= s state) i)) places)))

(def ^:private choose
  [[:lda :pad/pressed] [:and [:imm (bit-or (hw/buttons :down) (hw/buttons :select))]]
   (gen/when-flag :not-zero
     (sound/play (:join sounds))
     [:inc :levels/choice]
     [:lda :levels/choice] [:cmp [:imm (count places)]]
     (gen/when-flag :carry (gen/move :levels/choice [:imm 0])))
   (rt/when-pressed :up
     (sound/play (:join sounds))
     [:dec :levels/choice]
     (gen/when-flag :negative (gen/move :levels/choice [:imm (dec (count places))])))
   ;; an acorn points at it
   [:lda :levels/choice] (repeat 3 [:asl :a]) [:clc] [:adc [:imm (- (* 8 first-row) 4)]] [:sta :draw/y]
   (gen/move :draw/picture [:imm (pictures/picture :acorn)])
   (gen/move :draw/palette [:imm 2])
   (gen/move :draw/flip [:imm 0])
   (gen/move :rt/sx [:imm 28])
   (call pictures/draw-picture)])

(defn- part "Which part of its map the choice is, into `where`." [where]
  [[:ldx :levels/choice] [:lda :levels-part :x] [:sta where]])

(def ^:private begin
  "As if they'd got there by themselves, but with no acorns from before."
  [[:lda :pad/pressed] [:and [:imm (bit-or (hw/buttons :start) (hw/buttons :a))]]
   (gen/when-flag :not-zero
     (things/scatter-acorns)
     (call raccoon/put-back)
     [:lda :levels/choice] [:cmp [:imm (first-of :climbing)]]
     (gen/if-flag :no-carry
       [(part :checkpoint)
        (rt/transition :playing)]
       [(gen/move :boss/state (boss/state :gone))
        [:lda :levels/choice] [:cmp [:imm (first-of :hollow)]]
        (gen/if-flag :no-carry
          [(climb/set-out)
           (part :climb/reached)
           (rt/transition :climbing)]
          [[:lda :levels/choice] [:cmp [:imm (first-of :roofs)]]
           (gen/if-flag :no-carry
             [(part :hollow/room)
              (rt/transition :hollow)]
             [(chase/set-out)
              (part :checkpoint)
              (rt/transition :roofs)])])]))])

(def state
  (-> (menu/idle-screen :levels picture [206 184]
                        choose
                        begin
                        (rt/when-pressed :b (rt/transition :title)))
      (update :enter #(vector (rt/stop-music) %))))

(defn come-back "For the end of a map's turn." []
  (rt/when-pressed :select (rt/transition :levels)))
