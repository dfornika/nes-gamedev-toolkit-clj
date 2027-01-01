(ns shroomie.climb
  "The second map: up the great tree, to bed.

  It's four screens high, and the camera follows the higher mushroom, down as well as up: falling
  off a branch costs height and nothing else. (With two, one who's left below the screen drops in beside the
  other.) The branches can be jumped up through. As they climb, the sun goes down.

  Heights are counted in cartridj.tall's window, so they change when it moves: `shift`."
  (:require [cartridj.mmc3 :as mmc3]
            [cartridj.objects :as objects]
            [cartridj.runtime :as rt]
            [cartridj.sound :as sound]
            [cartridj.tall :as tall]
            [shroomie.forest :as forest]
            [shroomie.mushroom :as mushroom]
            [shroomie.pictures :as pictures]
            [shroomie.sounds :refer [sounds]]
            [shroomie.things :as things]
            [shroomie.title :as title]
            [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(def variables
  [[:climb {:reached :u8                   ; which of forest/climb-starts they start from
            :on :u8                        ; the height of whoever the camera's on
            :sky :u8                       ; the color that's behind everything
            :row :u8}]])

(def ^:private last-top (- forest/climb-height 15))

(defn- window-for "The window's top, for starting on `row`: he's about two thirds down the screen." [row]
  (-> (- row 9) (max 0) (min last-top)))

;; ---------------------------------------------------------------------------
;; Sunset

(def ^:private dusk
  "The sky's color by the window's top: [from this row up, color]."
  [[60 (long (first pictures/palettes))] [41 0x0C] [33 0x02] [26 0x03] [19 0x04] [13 0x05] [8 0x16] [3 0x26]])

(def tables
  {:climb-sky (vec (for [top (range (inc last-top))] (last (last (filter #(<= top (first %)) dusk)))))
   :climb-acorn-places (conj (vec (mapcat (fn [[t c r]] [(objects/type-id things/pool t) (* 16 c) r]) forest/climb-acorns)) 0)
   :climb-foe-places (conj (vec (mapcat (fn [[t c r]] [(objects/type-id things/pool t) (* 16 c) r]) forest/climb-foes)) 0)
   :climb-start-x (mapv #(* 16 (first %)) forest/climb-starts)
   :climb-start-y (mapv (fn [[_ row]] (* 16 (- row (window-for row)))) forest/climb-starts)
   :climb-start-top (mapv (comp window-for second) forest/climb-starts)
   ;; the row that's high enough for the next one; there's no getting above 0
   :climb-next (conj (mapv second (rest forest/climb-starts)) 0)})

(defn paint-sky
  "If what's behind everything should be another color by now, ask for it: the one in `colors` at `i`."
  [i colors]
  [[:ldx i] [:lda colors :x]
   [:cmp :climb/sky]
   (gen/when-flag :not-equal
     [:sta :climb/sky]
     (rt/queue 0x3F00 :climb/sky))])

;; ---------------------------------------------------------------------------
;; The window moves

(def ^:private heights [(gen/whole :player/y) :player/cap-y (gen/whole :partner/y) :partner/cap-y])

(defn- shift-things
  "Every thing 16 down, or (`n` is -16) up."
  [n]
  (objects/each things/pool
    (gen/add16 (objects/field16 things/pool :y) [:imm (bit-and 0xFFFF n)])))

(def ^:private went-up
  (sub/sub
   :window-went-up
   "The window's gone up a block, so everything in it is 16 pixels lower. (What goes off its bottom stays there.)"
   [(for [y heights]
      [(gen/with-operand :lda y) [:clc] [:adc [:imm 16]]
       (gen/when-flag :carry [:lda [:imm 0xFF]])
       (gen/with-operand :sta y)])
    (shift-things 16)]))

(def went-down
  (sub/sub
   :window-went-down
   "The window's gone down a block, so everything in it is 16 pixels higher."
   [(for [y heights]
      [(gen/with-operand :lda y) [:sec] [:sbc [:imm 16]]
       (gen/when-flag :no-carry [:lda [:imm 0]])
       (gen/with-operand :sta y)])
    (shift-things -16)]))

(def look
  (sub/sub
   :look-up
   "Follow the higher mushroom of those who are playing. Not one who's only just come back, if there's
  another: he's dropping in from above."
   (let [settled (fn [mode safe y]
                   [(mushroom/mode= mode :playing
                      [:lda safe]
                      (gen/when-flag :zero
                        (gen/with-operand :lda y) [:cmp :climb/on]
                        (gen/when-flag :no-carry [:sta :climb/on])))])
         any (fn [mode y] (mushroom/mode= mode :playing (gen/move :climb/on y)))]
     [(gen/move :climb/on [:imm 0xFF])
      (settled :player/mode :player/safe (gen/whole :player/y))
      (settled :partner/mode :partner/safe (gen/whole :partner/y))
      [:lda :climb/on] [:cmp [:imm 0xFF]]
      (gen/when-flag :equal
        (any :partner/mode (gen/whole :partner/y))
        (any :player/mode (gen/whole :player/y)))
      [:lda :climb/on] [:cmp [:imm 0xFF]]
      (gen/when-flag :not-equal              ; (somebody's here)
        (tall/follow forest/climb :climb/on {:above 104 :below 136 :most 5
                                             :up (call went-up) :down (call went-down)}))
      (paint-sky :tall/top :climb-sky)])))

;; ---------------------------------------------------------------------------
;; Starting, and getting there

(defn spawn-from
  "Spawn what's in the table `places` (type, x and row, for each, and then 0), where it is from the
  window. `start` is code to put in Y where to start in it, if that isn't 0."
  [places & start]
  (let [done (asm/genlabel "spawned")
        y (objects/field16 things/pool :y)]
    [(or start [:ldy [:imm 0]])
     (gen/forever
       [:lda places :y] [:beq done]
       [:sta :rt/temp]
       (objects/find-free things/pool)
       [:bcs done]
       [:lda :rt/temp] [:sta :thing/type :x]
       [:iny] [:lda places :y] [:sta :thing/x :x]
       [:lda [:imm 0]] [:sta :thing/x-hi :x] [:sta :thing/y-hi :x]
       [:sta :thing/dir :x] [:sta :thing/timer :x] [:sta :thing/phase :x] [:sta :thing/bob :x]
       [:iny] [:lda places :y] [:sec] [:sbc :tall/top]
       [:sta :thing/y :x]
       (gen/when-flag :no-carry [:dec :thing/y-hi :x])
       (repeat 4 [(gen/with-operand :asl (gen/lo y)) (gen/with-operand :rol (gen/hi y))])
       [:iny])
     [:label done]]))

(defn set-out
  "For when they've got to the foot of the tree: none of its acorns found, and start at the bottom."
  []
  [(objects/clear things/pool)
   (gen/move :climb/reached [:imm 0])
   (gen/move :tall/top [:imm 0])
   (spawn-from :climb-acorn-places)])

(def ^:private put-at-start
  (sub/sub
   :put-on-tree
   "Both mushrooms where they've got to, the things where they are from there, and the enemies back."
   (let [move-window (asm/genlabel "window")
         put [[:ldx :climb/reached]
              [:lda :climb-start-x :x] [:sta (gen/lo mushroom/player-x)]
              (gen/move (gen/hi mushroom/player-x) [:imm 0])
              [:lda :climb-start-y :x] [:sta (gen/whole :player/y)]]]
     [(call mushroom/put-at-start)
      (call mushroom/swap-players)
      put
      (gen/subtract (gen/lo mushroom/player-x) [:imm 12])
      (call mushroom/swap-players)
      put
      (objects/each things/pool
        [:cmp [:imm (objects/type-id things/pool :acorn)]]
        (gen/when-flag :not-equal (objects/remove-it things/pool)))
      ;; the acorns are where they were from the old window: a block at a time to the new one
      [:label move-window]
      [:ldx :climb/reached]
      [:lda :climb-start-top :x] [:cmp :tall/top]
      (gen/when-flag :not-equal
        (gen/if-flag :carry
          [[:inc :tall/top] (shift-things -16)]
          [[:dec :tall/top] (shift-things 16)])
        [:jmp move-window])
      (spawn-from :climb-foe-places)
      (gen/move16 :world/end [:imm 240])
      (gen/move16 :edge/left [:imm 3])
      (gen/move16 :edge/right [:imm 238])])))

(def enter
  [(call put-at-start)
   (rt/draw-screen
    (title/show-game)
    (rt/show-tiles :tree :mmc3)
    [:ldx :climb/reached] [:lda :climb-start-top :x] [:sta :climb/row]
    mmc3/turn-on-ram
    (rt/banked-tall-level :climb forest/climb :climb/row (mmc3/mirror :horizontal))
    (gen/move :climb/sky [:imm 0xFF]))
   (rt/play-song :climb)])

(def get-there
  (sub/sub
   :get-there
   "The mushroom in :player, if he's standing: has he got as far as the next place to start from, or to his own door?"
   [[:lda :player/on-ground]
    (gen/when-flag :not-zero
      [:lda (gen/whole :player/y)] (repeat 4 [:lsr :a]) [:clc] [:adc :tall/top] [:sta :climb/row]
      [:ldx :climb/reached]
      [:lda :climb-next :x] [:cmp :climb/row]
      (gen/when-flag :carry [:inc :climb/reached] (sound/play (:join sounds)))
      (let [[column row] forest/climb-door]
        [[:lda :climb/row] [:cmp [:imm row]]
         (gen/when-flag :equal
           (gen/when-close [(gen/lo mushroom/player-x) :climb/row] [[:imm (* 16 column)] :climb/row] 6
             (sound/play (:join sounds))
             (gen/move :hollow/room [:imm 0])
             (rt/transition :downstairs)))]))]))
