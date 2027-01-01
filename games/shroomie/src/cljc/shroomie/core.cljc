(ns shroomie.core
  "Shroomie: a small, squishy platformer, for one mushroom or two together. They run
  and bounce through a forest four screens wide, collecting acorns. Mind the pits, the
  beetles and the bees (jump on those).

  The art and the map are drawn in resources/assets, at the top of the
  repository; `clojure -T:build art` turns them into shroomie.art.

  What's new here, beside the other platformers:

  - the cartridge is an MMC3 (cartridj.mmc3), whose interrupt partway down the
    picture lets the sky and treetops scroll at half the forest's speed
    (the runtime's :split), so they look far away.
  - Shroomie has 16 pictures, and which one is showing depends on what he's
    doing (`pick-pose`): in the air, on how fast he's rising or falling, and
    for a moment after he lands, he's squashed.
  - two can play. All the code that moves a mushroom moves the one in :player, with
    the controller in :pad. The other is kept in :partner, and each frame they
    change places (`swap-players`), take a turn, and change back.

  At the REPL: (play! (shroomie.core/build)). Left and Right to run, A to jump (hold
  it for higher), Down to crouch. The title asks for one player or two; and
  Start on controller 2 joins in, at any time. Land on
  the other mushroom to be thrown high."
  (:require [cartridj.chr :as chr]
            [cartridj.font :as font]
            [cartridj.hardware :as hw]
            [cartridj.objects :as objects]
            [cartridj.palette :as palette]
            [cartridj.platformer :as platformer]
            [cartridj.runtime :as rt :refer [transition]]
            [cartridj.screen :as screen]
            [cartridj.sound :as sound]
            [shroomie.art :as art]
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
   :hurt-speed 3.5})

(def body
  "Shroomie, as cartridj.platformer wants a body described. He's a bit
  narrower than his cap."
  (merge {:x :player/x :y :player/y :vx :player/vx :vy :player/vy
          :wide? true :on-ground :player/on-ground
          :left 3 :right 12 :top 2 :height 16}
         (select-keys physics [:gravity :max-fall])))

(def sounds
  {:jump  {:channel :pulse1 :hz 180 :duty 2 :decay 4
           :sweep {:period 1 :shift 3 :up? true}}       ; boing
   :acorn {:channel :pulse2 :hz 1180 :duty 1 :decay 2}
   :stomp {:channel :pulse1 :hz 420 :duty 2 :decay 3
           :sweep {:period 1 :shift 2 :up? false}}
   :hurt  {:channel :pulse1 :hz 300 :duty 3 :decay 6
           :sweep {:period 2 :shift 3 :up? false}}
   :join  {:channel :pulse2 :hz 660 :duty 2 :decay 5}
   :fall  {:channel :pulse1 :hz 500 :duty 1 :decay 9
           :sweep {:period 3 :shift 4 :up? false}}})

(def tune
  (let [beat 15]
    (for [[note beats] [[:c3 1] [:g3 1] [:e3 1] [:g3 1]  [:c3 1] [:g3 1] [:e3 2]
                        [:f3 1] [:a3 1] [:c4 1] [:a3 1]  [:f3 1] [:a3 1] [:c4 2]
                        [:g3 1] [:b3 1] [:d4 1] [:b3 1]  [:g3 1] [:b3 1] [:d4 2]
                        [:e4 1] [:c4 1] [:g3 1] [:e3 1]  [:c3 2] [:rest 2]]
          part [[note (- (* beat beats) 3)] [:rest 3]]]  ; a gap, so each note is plucked
      part)))

;; ---------------------------------------------------------------------------
;; The background's tiles: the font, then the forest

(defn- add-tiles
  "Number the 8x8 tiles of a 16x16 drawing, adding those `tiles` hasn't got. [tiles numbers]"
  [tiles pixels]
  (reduce (fn [[tiles numbers] tile]
            (let [i (.indexOf #?(:clj ^java.util.List tiles :cljs (to-array tiles)) tile)]
              (if (neg? i)
                [(conj tiles tile) (conj numbers (count tiles))]
                [tiles (conj numbers i)])))
          [tiles []]
          (chr/tiles pixels)))

(def ^:private palette-number
  (into {} (map-indexed (fn [i [n _]] [n i]) art/background-palettes)))

(def ^:private block-name #(keyword (str "block-" %)))

(def ^:private made
  "{:tiles [...] :metatiles {...}} (the font's first tile is blank, and so is the forest's)"
  (reduce (fn [acc [ch {:keys [palette kind pixels]}]]
            (let [[tiles numbers] (add-tiles (:tiles acc) pixels)]
              (-> (assoc acc :tiles tiles)
                  (assoc-in [:metatiles (block-name ch)]
                            {:tiles numbers :palette (palette-number palette) :kind kind}))))
          {:tiles (vec font/tiles)
           :metatiles {:nothing {:tiles [0 0 0 0] :palette (palette-number :leaves)}}}
          (sort-by key art/blocks)))

(def tiles (:tiles made))
(def metatiles (:metatiles made))

(def legend
  (into {\. :nothing \P :nothing \* :nothing \% :nothing \& :nothing}
        (for [ch (keys art/blocks)] [ch (block-name ch)])))

;; ---------------------------------------------------------------------------
;; The map

(def level (screen/level {:metatiles metatiles :legend legend :rows art/rows}))

(def level-width (* 16 (:columns level)))

(def acorns (objects/in-drawing art/rows {\* :acorn}))
(def foes (objects/in-drawing art/rows {\% :beetle \& :bee}))

(def start
  (let [[[_ x y] :as starts] (objects/in-drawing art/rows {\P :start})]
    (when-not (= 1 (count starts))
      (throw (ex-info (str "The map needs one P, for where Shroomie starts; it has " (count starts)) {})))
    {:x x :y y}))

(defn- clearing
  "A screen of forest, with words in the middle. (Its blocks' palettes have to suit
  the words: color 1 of :leaves is a bright green.)"
  [text]
  (screen/screen
   {:metatiles metatiles :legend legend :text text
    :rows ["ssscdsssssssssss"
           "sssssssssscdssss"
           "wxyzwxyzwxyzwxyz"
           "WXYZWXYZWXYZWXYZ"
           "i..............i"
           "i..............i"
           "i..............i"
           "i..............i"
           "i..............i"
           "i..............i"
           "i..............i"
           "i.op.,.....,op.i"
           "================"
           "################"
           "################"]}))

(def screens
  {:title (clearing [[12 10 "SHROOMIE"] [12 14 "1 PLAYER"] [12 16 "2 PLAYERS"]])
   :won   (clearing [[8 10 "ALL THE ACORNS!"] [11 14 "PRESS START"]])})

(def palettes
  (palette/palettes
   {:backdrop art/backdrop
    :background (mapv second art/background-palettes)
    :sprites [(:mushroom art/sprite-palettes)
              (assoc (:mushroom art/sprite-palettes) 1 0x11)      ; the second mushroom: blue for red
              (:acorn art/sprite-palettes)                        ; acorns, bees and the count
              (:beetle art/sprite-palettes)]}))

;; ---------------------------------------------------------------------------
;; The sprites' tiles: digits, then the characters'. Every picture is 16x16, two
;; tiles by two, and has a number: mushroom.aseprite's are first, so they're its
;; frames from 0. :picture-tiles and :picture-flips have four bytes for each.

(def ^:private digits
  (vec (for [tile (subvec (vec font/tiles) (font/tile-of \0) (inc (font/tile-of \9)))
             :let [drawn (map bit-or (take 8 tile) (drop 8 tile))]]
         (vec (concat drawn drawn)))))     ; in color 3, the lightest

(def sprite-tiles (into digits (map chr/tile) art/sprite-tiles))

(def ^:private characters [:mushroom :acorn :beetle :bee])

(def ^:private first-picture
  (zipmap characters (reductions + 0 (map #(count (:frames (art/characters %))) characters))))

(defn picture
  "The number of a character's picture: the `i`th of those tagged `tag`."
  ([character] (first-picture character))
  ([character tag i] (+ (first-picture character) (first (get-in art/characters [character :tags tag])) i)))

(def ^:private frames (mapcat #(:frames (art/characters %)) characters))
(def ^:private picture-tiles (vec (for [f frames, t (:tiles f)] (+ t (count digits)))))
(def ^:private picture-flips (vec (mapcat :flips frames)))

(def pose
  "Shroomie's pictures."
  (into {:stand (picture :mushroom :idle 0) :walk (picture :mushroom :walk 0)}
        (map-indexed (fn [i p] [p (picture :mushroom :jump i)])
                     [:crouch :spring :rise :float :fall :splat :rebound :settle])))

;; ---------------------------------------------------------------------------
;; Shroomie

(def things
  "Acorns and enemies. An enemy's :timer is how long it'll still be lying there squashed,
  0 if it isn't; :phase and :home are for bees (`update-foes`)."
  (objects/pool :thing 24 [:acorn :beetle :bee]
                (array-map :x :u8 :x-hi :u8 :y :u8 :dir :u8 :timer :u8 :phase :u8 :home :u8)))

(def modes {0 :absent 1 :playing 2 :hurt 3 :away})
(def ^:private mode (into {} (map (fn [[n k]] [k [:imm n]])) modes))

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
             :palette :u8))

(def ^:private player-size 18)             ; bytes

(def variables
  [[:player player-fields {:doc "The mushroom whose turn it is: the first, except during the second's turn"}]
   [:partner player-fields {:doc "The other one"}]
   [:draw {:left :u8 :right :u8 :y :u8 :picture :u8 :palette :u8 :flip :u8}]
   [:far {:x :u16}]                        ; how far the sky has scrolled
   [:focus {:x :u16 :aim :u16 :by :u16}]   ; what the camera's on, and what it should be
   [:edge {:left :u16 :right :u16}]        ; as far as the mushrooms can go: the screen's sides
   [:acorns-left :u8]
   [:found [:array 2 :u8] {:doc "Acorns collected: two decimal digits"}]
   (:variable things)])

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

(defn- mode= "Run `then` if the mushroom in `who` is in mode `m`." [who m & then]
  [[:lda who] [:cmp (mode m)] (apply gen/when-flag :equal then)])

(def ^:private splat-frames 16)

(def pick-pose
  (sub/sub
   :pick-pose
   "Choose Shroomie's picture (:player/pose). Uses A."
   (let [chosen (asm/genlabel "chosen")
         walk (asm/genlabel "walk")
         up (asm/genlabel "up")
         show (fn [p] [[:lda [:imm (pose p)]] [:jmp chosen]])]
     [(mode= :player/mode :hurt (show :splat))
      [:lda :player/on-ground]
      (gen/when-flag :zero
        ;; in the air: stretched when he's going fast, round at the top.
        ;; (The speed's whole part, with its sign bit flipped, so that
        ;; going up fast is the smallest number)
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
      [:sta :player/pose]])))

(def draw-picture
  (sub/sub
   :draw-picture
   "Draw picture :draw/picture at :rt/sx across the screen and :draw/y down it, in
  palette :draw/palette; flipped left to right if :draw/flip is $40 and not 0: then each
  sprite is, and the left ones and right ones change places. Uses A, X and Y."
   [[:lda :draw/flip]
    (gen/if-flag :zero
      [(gen/move :draw/left :rt/sx)
       [:clc] [:adc [:imm 8]] [:sta :draw/right]]
      [(gen/move :draw/right :rt/sx)
       [:clc] [:adc [:imm 8]] [:sta :draw/left]])
    [:dec :draw/y]                         ; (the PPU draws a sprite one line below the y it's given)
    [:lda :draw/picture] [:asl :a] [:asl :a] [:tay]
    [:ldx :rt/oam-next]
    (for [[i [side dy]] (map-indexed vector [[:draw/left 0] [:draw/right 0] [:draw/left 8] [:draw/right 8]])
          :let [at (fn [field] [:+ :oam (+ (* 4 i) field)])]]
      [[:lda :draw/y] (when (pos? dy) [[:clc] [:adc [:imm dy]]]) [:sta (at 0) :x]
       [:lda [:+ :picture-tiles i] :y] [:sta (at 1) :x]
       [:lda [:+ :picture-flips i] :y] [:eor :draw/flip] [:ora :draw/palette] [:sta (at 2) :x]
       [:lda side] [:sta (at 3) :x]])
    [:txa] [:clc] [:adc [:imm 16]] [:sta :rt/oam-next]]))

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
    (call draw-picture)]))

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

(def put-at-start
  (sub/sub
   :put-at-start
   "Put both mushrooms where the map has them, standing still, the second a little
  behind. One who was hurt or away is back; one who's absent stays so."
   (let [put (sub/sub
              :put-one
              "Put the mushroom in :player at the start. Uses A."
              [(gen/move :player/x [:imm 0])
               (gen/move16 player-x [:imm (:x start)])
               (gen/move16 :player/y [:imm (gen/fixed (:y start))])
               (gen/move16 :player/vx [:imm 0])
               (gen/move16 :player/vy [:imm 0])
               [:lda [:imm 0]]
               [:sta :player/facing] [:sta :player/landed] [:sta :player/timer] [:sta :player/thrown]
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

(def move-shroomie
  (sub/sub
   :move-shroomie
   "Left and Right run, A jumps; platformer/move-body does the rest."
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

(defn- throw-up "Send the mushroom in :player up at `speed`, having landed on something." [speed]
  [(gen/move16 :player/vy [:imm (gen/fixed (- speed))])
   (gen/move :player/thrown [:imm 1])])

(defn- when-landing-on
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

(def meet-partner
  (sub/sub
   :meet-partner
   "Landing on the other mushroom squashes him for a moment, and throws this one high.
  (Not while this one's blinking: he comes back right above the other.)"
   [[:lda :player/safe]
    (gen/when-flag :zero
      (mode= :partner/mode :playing
        (gen/when-close [player-x (gen/whole :player/y)] [partner-x (gen/whole :partner/y)] 13
          (when-landing-on (gen/whole :partner/y)
            [(throw-up (:trampoline-speed physics))
             (gen/move :partner/landed [:imm splat-frames])
             (sound/play (:jump sounds))]
            nil))))]))

(def come-back
  (sub/sub
   :come-back
   "The mushroom in :player has been away long enough. If the other is playing, drop in
  where he is. If there's no other, or he's away too, they both go back to the
  start, keeping the acorns."
   (let [done (asm/genlabel "back")]
     [(mode= :partner/mode :playing
        (gen/move :player/x [:imm 0])
        (gen/move16 player-x partner-x)
        (gen/move16 :player/y [:imm (gen/fixed 8)])
        (gen/move16 :player/vx [:imm 0])
        (gen/move16 :player/vy [:imm 0])
        (gen/move :player/thrown [:imm 0])
        (gen/move :player/safe [:imm 120])
        (gen/move :player/mode (mode :playing))
        [:jmp done])
      (mode= :partner/mode :hurt             ; wait and see
        (gen/move :player/timer [:imm 1])
        [:jmp done])
      ;; (the camera is too far away to scroll there: the level is drawn afresh)
      (rt/restart)
      [:label done]])))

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
     [(mode= :player/mode :playing
        (gen/move16 :focus/aim player-x)
        (mode= :partner/mode :playing
          (gen/add16 :focus/aim partner-x)
          [:lsr [:+ :focus/aim 1]]
          [:ror :focus/aim])
        [:jmp move])
      (mode= :partner/mode :playing
        (gen/move16 :focus/aim partner-x)
        [:jmp move])
      [:jmp done]                            ; nobody to look at
      [:label move]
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
      [:lda :camera/x] [:ror :a] [:sta :far/x]])))

;; ---------------------------------------------------------------------------
;; Acorns and enemies

(def ^:private thing-x (objects/field16 things :x))
(def ^:private thing (partial objects/field things))

(def meet-foe
  (sub/sub
   :meet-foe
   "The mushroom in :player is touching the enemy in slot X: squash it if he's landing on it, or be hurt."
   [(gen/with-operand :lda (thing :timer))
    (gen/when-flag :zero                   ; (not squashed already)
      (when-landing-on (thing :y)
        [(gen/move (thing :timer) [:imm 24])
         (throw-up (:stomp-speed physics))
         (rt/when-held :a (gen/move16 :player/vy [:imm (gen/fixed (- (:jump-speed physics)))]))
         (sound/play (:stomp sounds))]
        [[:lda :player/safe]
         (gen/when-flag :zero
           (gen/move :player/mode (mode :hurt))
           (gen/move16 :player/vy [:imm (gen/fixed (- (:hurt-speed physics)))])
           (sound/play (:hurt sounds)))]))]))

(def meet-things
  (sub/sub
   :meet-things
   "Collect the acorns the mushroom in :player is touching, squash the enemies he lands
  on, and be hurt by the others."
   [(objects/each things
      (mode= :player/mode :playing           ; (still)
        (gen/when-close [player-x (gen/whole :player/y)] [thing-x (thing :y)] 13
          (objects/by-type things
            {:acorn [(objects/remove-it things)
                     (sound/play (:acorn sounds))
                     (gen/inc-decimal :found 2)
                     [:dec :acorns-left]
                     (gen/when-flag :zero (transition :won))]
             :beetle (call meet-foe)
             :bee (call meet-foe)}))))]))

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
       [(gen/compare16 thing-x [:imm (- level-width 17)]) (gen/when-flag :carry [:jmp blocked])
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
                     (gen/if-flag :zero (objects/remove-it things) fall)])
         resting [:lda :rt/frame]]
     [(objects/each things
        (objects/by-type things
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

(def bring-foes-back
  (sub/sub
   :bring-foes-back
   "Put every enemy where the map has it, and leave the acorns as they are."
   [(objects/each things
      [:cmp [:imm (objects/type-id things :acorn)]]
      (gen/when-flag :not-equal (objects/remove-it things)))
    (for [field [:dir :timer :phase :home]]
      (gen/fill (keyword "thing" (name field)) (:size things) [:imm 0]))
    (objects/spawn-all things :foe-places)]))

(def draw-things
  (sub/sub
   :draw-things
   "What's on the screen: acorns, bobbing up and down a pixel, and enemies. Then how many acorns there've been."
   (let [foe (fn [character walking every palette]
               [(gen/with-operand :lda (thing :timer))
                (gen/if-flag :not-zero
                  [:lda [:imm (picture character :squashed 0)]]
                  [[:lda :rt/frame] (repeat every [:lsr :a]) [:and [:imm 1]]
                   [:clc] [:adc [:imm (picture character walking 0)]]])
                [:sta :draw/picture]
                (gen/move :draw/palette [:imm palette])
                (gen/with-operand :lda (thing :dir))
                (gen/when-flag :not-zero [:lda [:imm 0x40]])
                [:sta :draw/flip]
                (gen/move :draw/y (thing :y))
                (call draw-picture)])
         acorn [(gen/move :draw/picture [:imm (picture :acorn)])
                (gen/move :draw/palette [:imm 2])
                (gen/move :draw/flip [:imm 0])]]
     [acorn
      (gen/move :rt/sx [:imm 12])
      (gen/move :draw/y [:imm 12])
      (call draw-picture)
      (rt/sprite-text 31 16 (for [i [0 1]] [[:lda [:+ :found i]]]) 2)
      (objects/each-rotating things
        (rt/on-screen thing-x
          (objects/by-type things
            {:acorn [acorn
                     [:lda :rt/frame] (repeat 5 [:lsr :a])     ; its lowest bit is now the carry: up or down
                     (gen/with-operand :lda (thing :y))
                     [:sbc [:imm 0]]
                     [:sta :draw/y]
                     (call draw-picture)]
             :beetle (foe :beetle :walk 3 3)
             :bee (foe :bee :fly 2 2)})))])))

;; ---------------------------------------------------------------------------
;; A turn each

(def take-turn
  (sub/sub
   :take-turn
   "A frame for the mushroom in :player, whatever he's up to."
   (let [done (asm/genlabel "turned")]
     [[:lda :player/safe]
      (gen/when-flag :not-zero [:dec :player/safe])
      (mode= :player/mode :playing
        (call move-shroomie)
        (mode= :player/mode :playing         ; (not in a pit)
          (call meet-partner)
          (call meet-things)
          (call pick-pose))
        [:jmp done])
      (mode= :player/mode :hurt              ; up, then down through everything
        (call pick-pose)
        (gen/add16 :player/vy [:imm (gen/fixed (:gravity physics))])
        (gen/add16 :player/y :player/vy)
        [:lda (gen/hi :player/vy)]
        (gen/when-flag :positive
          [:lda (gen/whole :player/y)] [:cmp [:imm 224]]
          (gen/when-flag :carry
            (gen/move :player/timer [:imm 45])
            (gen/move :player/mode (mode :away))))
        [:jmp done])
      (mode= :player/mode :away
        [:dec :player/timer]
        (gen/when-flag :zero (call come-back))
        [:jmp done])
      (rt/when-pressed :start                ; absent: join in
        (sound/play (:join sounds))
        (gen/move :player/timer [:imm 1])
        (gen/move :player/mode (mode :away)))
      [:label done]])))

;; ---------------------------------------------------------------------------
;; The game

(def draw-waiting
  (sub/sub
   :draw-waiting
   "The mushrooms standing in the middle of a screen: the second only if there is one."
   [(call pick-pose)
    (gen/move :rt/sx [:imm 120])
    (call draw-shroomie)
    (call swap-players)
    [:lda :player/mode]
    (gen/when-flag :not-zero
      (call pick-pose)
      (gen/move :rt/sx [:imm 98])
      (call draw-shroomie))
    (call swap-players)]))

(defn- idle-screen
  "A screen with the mushrooms standing on it. `update` is what else happens there."
  [name & update]
  {:enter [(call put-at-start)
           (gen/move :player/safe [:imm 0])
           (gen/move :partner/safe [:imm 0])
           (rt/draw-screen (rt/background name))]
   :update [(call draw-waiting)
            update]})

(def ^:private choose-players
  "The title's menu. What's chosen is :partner/mode: :absent for one player, :playing for two.
  Up, Down and Select change it; so does the second player's Start, to two."
  [[:lda :pad/pressed]
   [:and [:imm (bit-or (hw/buttons :up) (hw/buttons :down) (hw/buttons :select))]]
   (gen/when-flag :not-zero
     [:lda :partner/mode] [:eor [:imm 1]] [:sta :partner/mode]
     (sound/play (:join sounds)))
   [:lda :pad2/pressed] [:and [:imm (hw/buttons :start)]]
   (gen/when-flag :not-zero
     (sound/play (:join sounds))
     (gen/move :partner/mode (mode :playing)))
   ;; an acorn points at it
   (gen/move :draw/y [:imm 108])
   [:lda :partner/mode]
   (gen/when-flag :not-zero (gen/move :draw/y [:imm 124]))
   (gen/move :draw/picture [:imm (picture :acorn)])
   (gen/move :draw/palette [:imm 2])
   (gen/move :draw/flip [:imm 0])
   (gen/move :rt/sx [:imm 74])
   (call draw-picture)])

(def ^:private begin
  (rt/when-pressed :start
    (gen/fill :found 2 [:imm 0])
    (gen/move :acorns-left [:imm (count acorns)])
    (objects/clear things)
    (objects/spawn-all things :acorn-places)
    (transition :playing)))

(defn build
  "Build the cartridge. Returns {:rom the .nes file's bytes, :name, ...}."
  []
  (rt/program
   {:name "shroomie.nes"
    :mapper :mmc3
    :controllers 2
    :split {:line 64 :x :far/x}          ; the map's top four rows: the sky and treetops
    :variables variables
    :tiles tiles
    :sprite-tiles sprite-tiles
    :palettes palettes
    :screens screens
    :levels {:forest level}
    :metatiles metatiles
    :tables {:acorn-places (objects/placements things acorns)
             :foe-places (objects/placements things foes)
             :picture-tiles picture-tiles
             :picture-flips picture-flips
             :bee-wave [0 1 3 4 6 7 8 8 8 8 7 6 4 3 1 0]}
    :songs {:tune tune}
    :initial :title
    :states
    [[:title (idle-screen :title choose-players begin)]
     [:playing
      {:enter [(call put-at-start)
               (call bring-foes-back)
               (gen/move16 :focus/x [:imm (:x start)])
               (call look)
               (rt/draw-screen (rt/level :forest))
               (rt/play-song :tune)]
       :update [(call take-turn)
                (call swap-players)
                (call take-turn)
                (call swap-players)
                (call update-foes)
                (call look)
                (call draw-player)
                (call swap-players)
                (call draw-player)
                (call swap-players)
                (call draw-things)]}]
     [:won (update (idle-screen :won (rt/when-pressed :start (transition :title))) :enter #(vector (rt/stop-music) %))]]}))
