(ns poco.core-test
  "Plays The Legend of PoCo on the ClojureScript CPU by itself (see
  cartridj.harness): walking, the walk cycle, the walls, and the doors
  between screens."
  (:require [cljs.test :refer [deftest is testing]]
            [clojure.string :as str]
            [cartridj.font :as font]
            [cartridj.chr :as chr]
            [poco.art :as art]
            [poco.menu :as menu]
            [poco.room :as room]
            [poco.sounds :as sounds]
            [cartridj.hardware :as hw]
            [cartridj.sound :as sound]
            [cartridj.screen :as screen]
            [cartridj.tileset :as tileset]
            [poco.check :as check]
            [poco.items :as items]
            [poco.story :as story]
            [poco.talk :as talk]
            [poco.cave :as cave]
            [poco.choose :as choose]
            [poco.core :as poco]
            [poco.title :as title]
            [poco.world :as world]
            [nes.cartridge :as cartridge]
            [nes.rom :as nes-rom]
            [zeropage.cpu :as cpu]
            [zeropage.harness :as bare]
            [cartridj.harness :as harness]))

(defn- screen [m] (nth world/screen-names (harness/peek-at m :screen)))
(defn- facing [m] (nth art/directions (harness/peek-at m :facing)))
(defn- pose [m] (harness/peek-at m :pose))

(defn- walk!
  "Hold `button` for `n` frames, then let go, and wait for the coast to end."
  [m button n]
  (harness/hold! m button)
  (harness/frames! m n)
  (harness/hold! m)
  (harness/frames! m (inc (count poco/pace-speeds))))

(defn- walk-out!
  "Hold `button` until the screen changes (or `limit` frames), then let go
  at once. Returns how many frames it took."
  [m button limit]
  (let [from (screen m)]
    (harness/hold! m button)
    (let [n (loop [n 0]
              (if (or (not= from (screen m)) (>= n limit))
                n
                (do (harness/frame! m) (recur (inc n)))))]
      (harness/hold! m)
      n)))

(defn- finish-talking!
  "Press A until the text box closes (or 40 times)."
  [m]
  (loop [n 0]
    (when (and (= :talk (harness/state m)) (< n 40))
      (harness/press! m :a) (harness/frames! m 12)
      (recur (inc n)))))

(defn- window-rows
  "What's in the text box's window on the screen now: its three lines, and the top of its frame first."
  [m]
  (let [top (quot (harness/peek-at m :window) 8)
        base (tileset/tile art/tiles :box-font)
        letter (fn [col row]
                 (let [i (- (aget (:vram m) (+ 0x2000 (* 32 row) col)) base)]
                   (nth (concat font/characters (keys art/more-letters)) i "~")))]
    (vec (for [row [0 2 4 6]]
           (str/trim (apply str (map #(letter % (+ top row)) (range 4 28))))))))

(def bar-sprites "How many sprites the bar at the top takes: the hearts, and the coin counter's three." (+ poco/start-hearts 3))

(def home "The screen the game starts in." (:screen world/start))
(def park "The first screen with a teenager in it."
  (first (for [[n r] world/screens :when (seq (:enemies r))] n)))
(def house "The first screen with someone to talk to in it."
  (first (for [[n r] world/screens :when (seq (:npcs r))] n)))

(defn- the [screen-name] (get (into {} world/screens) screen-name))

(defn- start!
  "From the title into the first screen, as whoever the arrow's on."
  [m]
  (harness/press! m :start) (harness/frames! m 3)
  (harness/press! m :start) (harness/frames! m 3)
  m)

(defn- game
  "A game, started: in the first screen, at the start."
  []
  (let [m (harness/boot! (harness/console (poco/build)))]
    (harness/frames! m 2)
    (start! m)))

(defn- go-to!
  "Into screen `to`, the player's top left at x, y, the screen drawn afresh
  (the items screen and back is the way to ask)."
  [m to x y]
  (harness/poke-at! m :screen (.indexOf world/screen-names to))
  (harness/set-whole! m :player/x x)
  (harness/set-whole! m :player/y y)
  (harness/press! m :start) (harness/frames! m 3)
  (harness/press! m :start) (harness/frames! m 3)
  m)

(deftest every-screen-is-drawn-as-its-map-says
  (let [m (doto (game) (harness/poke-at! :items 0))]   ; (an item they have isn't lying about)
    (doseq [[screen-name _] world/screens
            :let [m (go-to! m screen-name 100 100)
                  drawn (vec (for [i (range 1024)] (aget (:vram m) (+ 0x2000 i))))]]
      (is (= (screen/nametable (get world/screen-data screen-name)) drawn)
          (str "video memory has the screen " screen-name " (tiles, then attributes)")))))

(deftest a-picture-stands-in-its-screen
  (let [[screen-name {:keys [pictures rows]}] (first (filter (comp seq :pictures second) world/screens))
        {:keys [picture] [c0 r0] :at} (first pictures)
        {:keys [blocks doors] [w h] :size} (art/pictures picture)
        kind-at (fn [[c r]] (get-in art/metatiles [(world/legend (get-in rows [(+ r0 r) (+ c0 c)])) :kind]))]
    (testing "its blocks are in the map: walls, but for its doors"
      (is (seq doors))
      (doseq [at (keys blocks)]
        (is (= (if (some #{at} doors) :door :solid) (kind-at at)) (str at))))
    (testing "walking up into it, away from its door, stops you"
      (let [c (first (remove (set (map first doors)) (range w)))
            m (go-to! (game) screen-name (* 16 (+ c0 c)) (- (* 16 (+ r0 h 1)) 20))]
        (walk! m :up 40)
        (is (= screen-name (screen m)))
        (is (<= (* 16 (+ r0 h)) (+ 26 (second (harness/where m :player)))) "the feet are still below it")))
    (testing "it has to fit on the screen, under the bar"
      (doseq [at [[(- 17 w) 1] [0 0] [0 (- 16 h)]]]
        (is (thrown-with-msg? js/Error #"off the screen"
                              (#'world/with-pictures :test {:rows rows :pictures [{:picture picture :at at}]})))))))

(deftest every-area-has-its-own-tiles
  (let [{:keys [chr symbols]} (poco/build)
        tile (fn [bank n] (vec (take 16 (drop (+ (* 4096 bank) (* 16 n)) chr))))
        m (doto (game) (harness/poke-at! :items 0))]   ; (an item they have isn't lying about)
    (testing "every set has the tiles that any screen can need, with the same numbers"
      ;; (but the title's: there's no text box there, and nothing to pick up)
      (doseq [tiles (conj (vals (dissoc (into {} poco/tile-banks) :title-picture)) (:tiles art/tiles))
              :let [shared (count art/shared-tiles)]]
        (is (= art/shared-tiles (vec (take shared tiles))))
        (is (<= (count tiles) 256))))
    (testing "in each screen, the tiles that are showing make up what's drawn"
      (doseq [[screen-name {:keys [rows] :as details}] world/screens]
        (go-to! m screen-name 100 100)
        (let [bank (:tile-bank @(:mmc1 m))
              drawings (into {} (map (juxt :id :pixels)) (:metatiles art/background))]
          (is (= (get symbols (keyword "tiles" (name (world/area-of details)))) bank) (str screen-name))
          (is (every? true?
                      (for [[r row] (map-indexed vector rows), [c ch] (map-indexed vector row)
                            :let [at (fn [x y] (aget (:vram m) (+ 0x2000 (* 32 (+ (* 2 r) y)) (* 2 c) x)))]]
                        (= (chr/tiles (drawings (world/legend ch)))
                           (mapv #(tile bank %) [(at 0 0) (at 1 0) (at 0 1) (at 1 1)]))))
              (str screen-name)))))
    (testing "the items screen has the ones it shares with the title"
      (harness/poke-at! m :items 1)
      (go-to! m :field-right 100 100)
      (harness/press! m :start) (harness/frames! m 3)
      (is (= [:items 0] [(harness/state m) (:tile-bank @(:mmc1 m))]))
      (harness/press! m :start) (harness/frames! m 3)
      (is (= (get symbols :tiles/world) (:tile-bank @(:mmc1 m))) "back to the field's"))))

(deftest areas-are-made-from-their-maps
  (let [house (fn [p] {:rows ["...."] :pictures [{:picture p :at [1 1]}]})
        areas (fn [& screens] (into {} (world/areas-of (map-indexed (fn [i s] [(keyword (str "screen-" i)) s]) screens))))]
    (testing "a screen's area is the one it says, or its picture's, or the world"
      (is (= [:park :brents-house :world]
             (map world/area-of [(assoc (house :brents-house) :area :park) (house :brents-house) {}]))))
    (testing "an area has what its screens' maps use, once, and nothing else"
      (let [{:keys [park world]} (areas {:area :park :rows [".f"]} {:area :park :rows [".T"]} {:rows ["~~"]})]
        (is (= [:flowers :grass :tree] (:blocks park)))
        (is (= [:water] (:blocks world)))
        (is (= (count (:tiles park)) (count (distinct (:tiles park)))))
        (is (= #{} (set (filter (set (drop (count art/shared-tiles) (:tiles park)))
                                (drop (count art/shared-tiles) (:tiles world))))))))
    (testing "two houses can be in one area, if they fit"
      (let [ids (fn [p] (vals (:blocks (art/pictures p))))
            row (fn [p] (apply str (map (into {} (map (fn [[ch id]] [id ch])) world/legend) (ids p))))
            {:keys [street]} (areas {:area :street :rows [(row :jeffs-house)]} {:area :street :rows [(row :tylers-house)]})]
        (is (= (set (concat (ids :jeffs-house) (ids :tylers-house))) (set (:blocks street))))))
    (testing "an area that needs too much says which screens it has"
      (with-redefs [world/most-in-area 60]
        (is (thrown-with-msg? js/Error #"The area :park needs \d+ tiles.*:screen-0"
                              (areas {:area :park :rows [(apply str (keys world/legend))]})))))))

(deftest the-game-starts-at-the-start
  (let [m (game)]
    (is (= (:screen world/start) (screen m)))
    (is (= [(:x world/start) (:y world/start)] (harness/where m :player)))
    (is (= :down (facing m)))
    (is (zero? (pose m)) "standing")))

(deftest walking-faces-and-animates
  (let [m (game)]
    (harness/hold! m :right)
    (harness/frames! m 4)
    (is (= :right (facing m)))
    (is (= [1] [(pose m)]) "the first step")
    (let [poses (set (for [_ (range 40)] (do (harness/frame! m) (pose m))))]
      (is (= #{1 2 3 4} poses) "every step of the cycle, and not standing"))
    (harness/hold! m)
    (harness/frames! m 2)
    (is (not (zero? (pose m))) "still coasting a little")
    (harness/frames! m (count poco/pace-speeds))
    (is (zero? (pose m)) "standing when they've stopped")
    (is (= :right (facing m)) "still facing the same way")))

(deftest the-sprites-are-where-the-player-is
  (let [m (game)
        oam (harness/address-of m :oam)
        [x y] (harness/where m :player)
        sprites (for [i (range (count (art/pose-pieces :down 0)))]
                  (mapv #(harness/peek-at m (+ oam (* 4 i) %)) [0 1 2 3]))]
    (is (= (sort (map (fn [[_ _ dx dy]] [(+ y dy) (+ x dx)]) (map (fn [[t dx dy p]] [t p dx dy]) (art/pose-pieces :down 0))))
           (sort (map (fn [[y _ _ x]] [y x]) sprites))))))

(deftest a-teenager-stands-in-the-park
  (let [{:keys [x y]} (first (:enemies (the park)))
        pieces (art/character-pieces :teenager)
        player-pieces (count (art/pose-pieces :down 0))
        sprites-after-the-player (fn [m n]
                                   (for [i (range player-pieces (+ player-pieces n))]
                                     (harness/bytes-at m (+ (harness/address-of m :oam) (* 4 i)) 4)))]
    (testing "not in the first screen"
      (is (every? #(= 0xFF (first %)) (drop bar-sprites (sprites-after-the-player (game) (+ bar-sprites (count pieces)))))
          "(after the hearts and the coins, which come last)"))
    (testing "in the park, where the screen puts them"
      (let [m (go-to! (game) park 8 100)]
        (is (= park (screen m)))
        (is (= (sort (for [[_ dx dy] pieces] [(+ y dy) (+ x dx)]))
               (sort (map (fn [[sy _ _ sx]] [sy sx]) (sprites-after-the-player m (count pieces))))))))))

(deftest walls-stop-the-player
  (let [m (game)]
    (walk! m :left 80)
    (is (<= 13 (first (harness/where m :player)) 15) "the trees' edge is at x = 16, and the feet start 3 in")
    (is (= home (screen m)))))

(deftest walking-off-an-edge-goes-to-the-next-screen
  (let [m (game)
        next-screen (get-in (the home) [:exits :right])]
    (walk-out! m :right 300)
    (harness/frames! m 3)
    (is (= next-screen (screen m)))
    (is (<= 0 (first (harness/where m :player)) 10) "just inside the left edge")
    (walk-out! m :left 300)
    (harness/frames! m 3)
    (is (= home (screen m)) "and back again")
    (is (= :left (facing m)))
    (testing "the way is a gap: a wall elsewhere is just a wall"
      (let [m (go-to! (game) :prairie-centre 112 130)]
        (is (nil? (get-in (the :prairie-centre) [:exits :down])) "(there's no way south from the middle of Prairie Avenue)")
        (walk! m :down 200)
        (is (= :prairie-centre (screen m)) "so the south of it is a wall")
        (is (< (second (harness/where m :player)) 208))))))

(defn- full-speed-run
  "How far the player goes in 20 frames of holding `buttons`, once they're up to speed."
  [& buttons]
  (let [m (game)]
    (apply harness/hold! m buttons)
    (harness/frames! m 10)
    (let [[x y] (harness/where m :player)]
      (harness/frames! m 20)
      (let [[x2 y2] (harness/where m :player)] [(- x2 x) (- y2 y)]))))

(deftest diagonals-are-no-faster
  (let [[straight] (full-speed-run :right)
        [dx dy] (full-speed-run :right :up)]
    (is (<= (- (* 20 poco/walk-speed) 1) straight (* 20 poco/walk-speed)) "20 frames at the walking speed")
    (is (<= (- (* 20 poco/diagonal-speed) 2) dx (+ (* 20 poco/diagonal-speed) 1)) "slower along each axis")
    (is (<= (- (* 20 poco/diagonal-speed) 2) (- dy) (+ (* 20 poco/diagonal-speed) 1)))
    (is (< (+ (* dx dx) (* dy dy)) (* 1.1 straight straight)) "about as far as a straight line")))

(deftest walking-diagonally
  (let [facing (fn [m] (art/directions (harness/peek-at m :facing)))
        going (fn [& buttons] (fn [m] (apply harness/hold! m buttons) (harness/frames! m 10) m))]
    (testing "they go on facing the way they were"
      (is (= :right (facing ((going :right :up) ((going :right) (game))))))
      (is (= :up (facing ((going :right :up) ((going :up) (game)))))))
    (testing "unless it's neither of the two ways they're going"
      (is (= :left (facing ((going :left :up) ((going :right) (game))))))
      (is (= :up (facing ((going :up) ((going :right :up) ((going :right) (game)))))) "or they stop going that way"))
    (testing "x and y always move in the same frame"
      (doseq [[a b] [[:right :down] [:left :down] [:right :up] [:left :up]]]
        (let [m (game)]
          (go-to! m home 112 120)
          ;; (out of step, to start with)
          (harness/hold! m a) (harness/frames! m 7)
          (harness/hold! m a b) (harness/frame! m)
          (is (= [] (loop [n 0, [x y] (harness/where m :player), wrong []]
                      (if (= n 16)
                        wrong
                        (do (harness/frame! m)
                            (let [[x2 y2] (harness/where m :player)]
                              (recur (inc n) [x2 y2] (cond-> wrong (not= (abs (- x2 x)) (abs (- y2 y))) (conj [n (- x2 x) (- y2 y)]))))))))
              (str a b)))))
    (testing "with pictures of their own"
      (let [tiles (fn [pieces] (set (map first pieces)))
            drawn (fn [m] (set (for [i (range 64)] (harness/peek-at m (+ (harness/address-of m :oam) 1 (* 4 i))))))
            only (fn [slant] (reduce disj (tiles (mapcat #(art/pose-pieces slant %) (range 1 5)))
                                     (mapcat #(tiles (art/pose-pieces %1 %2)) (mapcat #(repeat 5 %) art/directions) (cycle (range 5)))))]
        (doseq [[buttons slant] [[[:right :down] :down-right] [[:left :up] :up-left]]]
          (is (some (only slant) (drawn ((apply going buttons) (game)))) (str slant)))
        (is (not-any? (only :down-right) (drawn ((going :right) (game)))))))))

(deftest walking-has-a-little-inertia
  (let [m (game) x0 (first (harness/where m :player))]
    (harness/hold! m :right)
    (harness/frames! m 3)
    (let [x3 (first (harness/where m :player))]
      (is (< (- x3 x0) (* 3 poco/walk-speed)) "getting going takes a few frames")
      (harness/frames! m 20)
      (harness/hold! m)
      (let [x-stop (first (harness/where m :player))]
        (harness/frames! m (inc (count poco/pace-speeds)))
        (is (> (first (harness/where m :player)) (+ x-stop 2)) "letting go, they coast a few pixels")
        (is (< (first (harness/where m :player)) (+ x-stop 8)) "and not far")
        (let [x-end (first (harness/where m :player))]
          (harness/frames! m 10)
          (is (= x-end (first (harness/where m :player))) "then they've stopped"))))))

(defn- door-block
  "The column and row of the first door block in screen `screen-name`'s map."
  [screen-name]
  (first (for [[r row] (map-indexed vector (:rows (the screen-name)))
               [c ch] (map-indexed vector row)
               :when (= :door (get-in art/metatiles [(world/legend ch) :kind]))]
           [c r])))

(defn- before-the-door!
  "The player just below the door block of the start screen, ready to walk up into it."
  [m]
  (let [[c r] (door-block home)]
    (go-to! m home (* 16 c) (- (* 16 (inc r)) 20))
    (harness/poke-at! m :facing (.indexOf art/directions :up))
    m))

(deftest the-house-has-a-door
  (let [m (before-the-door! (game))
        {:keys [to x y] door-facing :facing} (:door (the home))
        back (:door (the to))]
    (is (= home (screen m)))
    (walk-out! m :up 80)
    (harness/frames! m 3)
    (is (= to (screen m)) "walking into the door goes inside")
    (is (= door-facing (facing m)) "facing the way the door says")
    (is (= [x y] (harness/where m :player)) "where the door says")
    (testing "and out again"
      (walk-out! m :down 120)
      (harness/frames! m 3)
      (is (= home (screen m)))
      (is (= (:facing back) (facing m)))
      (is (= [(:x back) (:y back)] (harness/where m :player)) "in front of the door"))))

(deftest every-door-leads-where-it-says
  (doseq [[name details] world/screens
          {:keys [at to x y] door-facing :facing} (world/doors details)
          :when (not= to :cave)      ; (the cave has its own tests, below)
          :let [[c r] (or at (door-block name))
                bottom? (= r 14)   ; a door in the bottom row is walked down into
                m (game)]]
    (go-to! m name (* 16 c) (if bottom? (- (* 16 r) 28) (- (* 16 (inc r)) 20)))
    (harness/poke-at! m :facing (.indexOf art/directions (if bottom? :down :up)))
    (walk-out! m (if bottom? :down :up) 80)
    (harness/frames! m 3)
    (is (= to (screen m)) (str "the door at " [c r] " of " name " goes to " to))
    (is (= [x y] (harness/where m :player)) (str "the door at " [c r] " of " name " puts you where it says"))
    (is (= door-facing (facing m)))))

(defn- inside-the-house! [m]
  (let [{:keys [x y]} (:door (the home))]
    (go-to! m house x y)))

(deftest guests-bring-their-own-sprite-palettes
  (is (= #{:teenager} (art/guests-of :teenager)) "the teenager brings his black")
  (is (= #{:ron-body} (art/guests-of :ron)) "Ron brings his white shirt and blue shorts")
  (testing "Ron's moustache is in front of his face"
    (is (= (art/pieces :ron-moustache-01 false) (take 2 (art/character-pieces :ron))))
    (is (= (art/pieces :ron-body-01 false) (drop 2 (art/character-pieces :ron)))))
  (is (= [#{} #{:denise-body}] (map art/guests-of [:bruno :denise])) "so they can be in a room together")
  (is (= 2 art/guest-slot) "the player has one palette and the hearts and coins another, leaving two to a screen's guest")
  (testing "everything a character is drawn in is a palette the cartridge has"
    (doseq [kind [:teenager :ron :shopkeeper :bruno :denise]
            step (range 3)
            direction art/directions
            :let [palettes-used (set (for [[_ _ _ p] (art/character-pieces kind step direction)] (bit-and p 3)))]]
      (is (every? #(< % 4) palettes-used) (str kind step))))
  (testing "no screen has two guests"
    (doseq [[screen {:keys [npcs enemies]}] world/screens]
      (is (<= (count (distinct (mapcat #(art/guests-of (:kind %)) (concat npcs enemies)))) 1) (str screen)))))

(deftest the-players-sprite-palette-is-only-the-players
  (let [slots (fn [pieces] (set (map #(bit-and (nth % 3) 3) pieces)))]
    (testing "every picture of the player is drawn in it, and only it"
      (doseq [direction art/directions, step (range art/steps)]
        (is (= #{art/player-slot} (slots (art/pose-pieces direction step))) (str direction step))))
    (testing "and nothing else is, so the player's colors can change by themselves"
      (doseq [{:keys [name character sprites]} (:frames art/art)
              :when (not (#{:player :player-sword} character))]
        (is (not (contains? (slots sprites) art/player-slot)) (str name)))
      (is (not-any? #{art/player-slot} [(:palette art/heart-look) (:palette art/cursor-look) art/coin-slot poco/beetle-palette])))))

(defn- in-the-park!
  "A game with the stick, in the park next to the teenager: `gap` pixels
  from his feet, on his left, facing `direction`."
  [gap direction]
  (let [m (doto (game) (harness/poke-at! :items 2r1111) (harness/poke-at! :hearts 99))
        {:keys [x y]} (first (:enemies (the park)))]
    (go-to! m park 8 100)
    (harness/set-whole! m :player/x (- (+ x 3) gap 13))   ; feet's right edge, 12 in, is `gap` short of his
    (harness/set-whole! m :player/y y)
    (harness/poke-at! m :facing (.indexOf art/directions direction))
    m))

(defn- teenager-hp [m] (harness/peek-at m :enemy-hp))

(deftest the-stick-hits-the-teenager
  (testing "close enough, facing him: one hit a swing"
    (let [m (in-the-park! 4 :right)]
      (is (= 3 (teenager-hp m)))
      (harness/press! m :b)
      (harness/frames! m 16)
      (is (= 2 (teenager-hp m)) "one hit, not one for every frame")
      (harness/frames! m 20)
      (harness/press! m :b)
      (harness/frames! m 16)
      (is (= 1 (teenager-hp m)))))
  (testing "too far away"
    (let [m (in-the-park! 20 :right)]
      (harness/press! m :b)
      (harness/frames! m 16)
      (is (= 3 (teenager-hp m)))))
  (testing "facing the other way"
    (let [m (in-the-park! 4 :left)]
      (harness/press! m :b)
      (harness/frames! m 16)
      (is (= 3 (teenager-hp m)))))
  (testing "three hits and he's gone: not drawn, and not in the way"
    (let [m (in-the-park! 4 :right)
          {:keys [x]} (first (:enemies (the park)))
          oam-y (fn [m] (harness/peek-at m (+ (harness/address-of m :oam) (* 4 (+ 2 bar-sprites (count (art/pose-pieces :down 0)))))))]   ; (his coin takes 2)
      (is (not= 0xFF (oam-y m)) "he's drawn")
      (dotimes [_ 3]
        (harness/press! m :b)
        (harness/frames! m 24))
      (is (zero? (teenager-hp m)))
      (harness/frames! m 25)
      (is (= 0xFF (oam-y m)) "his sprites are hidden")
      (walk! m :right 40)
      (is (> (first (harness/where m :player)) (+ x 10)) "the player walks through where he stood"))))

(deftest the-swing-overlay-shows-the-box
  (let [draw (:draw (second poco/overlays))
        player {:x 100 :y 50}]
    (is (nil? (draw {:rt.state :screen :player player :facing :right :swing 0})))
    (let [[[_ {:keys [x y w h]}]] (draw {:rt.state :screen :player player :facing :right :swing 5})]
      (is (= [(+ 100 13) (+ 50 26) poco/swing-reach 6] [x y w h])))))

(def sword-bit (bit-shift-left 1 (first (keep-indexed (fn [i {:keys [id]}] (when (= id :sword) i)) items/items))))

(deftest the-sword-reaches-further-and-hits-harder
  (testing "a stick can't reach him from 14 pixels; the sword can, and it takes two hits off"
    (let [m (in-the-park! 14 :right)]
      (harness/press! m :b)
      (harness/frames! m 16)
      (is (= 3 (teenager-hp m)) "the stick falls short"))
    (let [m (in-the-park! 14 :right)]
      (harness/poke-at! m :items (bit-or 2r1111 sword-bit))
      (harness/press! m :b)
      (harness/frames! m 16)
      (is (= 1 (teenager-hp m)) "the sword hits for two")
      (harness/frames! m 20)
      (harness/press! m :b)
      (harness/frames! m 16)
      (is (zero? (teenager-hp m)) "and doesn't count below zero"))))

(defn- armed! [m] (harness/poke-at! m :items (bit-or 2r1111 sword-bit)) m)

(deftest the-sword-slashes
  (let [oam (fn [m] (for [i (range 64)
                          :let [[y tile a x] (harness/bytes-at m (+ (harness/address-of m :oam) (* 4 i)) 4)]
                          :when (not= 0xFF y)]
                      [x y tile a]))
        stages (range 1 (inc art/slash-stages))
        slash-tiles (set (for [d art/directions s stages [tile] (art/slash-pieces d s)] tile))
        slash (fn [m] (filter (fn [[_ _ tile]] (slash-tiles tile)) (oam m)))
        swing! (fn [m x y direction]
                 (go-to! m home x y)
                 (harness/poke-at! m :facing (.indexOf art/directions direction))
                 (harness/hold! m :b) (harness/frame! m)
                 (is (= 5 (pose m)) "the sword goes up first")
                 (is (empty? (slash m)))
                 (harness/hold! m))]
    (testing "the sword goes all the way round, each way"
      (doseq [direction art/directions
              :let [m (armed! (game))
                    [ox oy] (art/slash-places direction)
                    expected (fn [stage] (set (for [[tile dx dy a] (art/slash-pieces direction stage)]
                                                [(+ 80 ox dx) (+ 128 oy dy) tile a])))]]
        (swing! m 80 128 direction)
        (let [seen (loop [n 0 seen []]
                     (if (= n poco/sword-frames) seen (let [now (set (slash m))] (harness/frame! m) (recur (inc n) (conj seen now)))))]
          (is (= (map expected stages) (remove empty? (dedupe seen))) (str direction)))
        (harness/frames! m 3)
        (is (empty? (slash m)) "and it's gone")
        (is (zero? (pose m)))))
    (testing "at the side of the screen, what's past the edge isn't drawn on the other side"
      (let [m (armed! (game))]
        (swing! m 6 128 :left)
        (dotimes [_ poco/sword-frames]
          (harness/frame! m)
          (is (every? (fn [[x]] (< x 32)) (slash m))))))
    (testing "the stick has none"
      (let [m (doto (game) (harness/poke-at! :items 2r1111))]
        (swing! m 80 128 :right)
        (harness/frames! m 3)
        (is (empty? (slash m)))))))

(deftest the-sword-reaches-as-far-as-its-slash
  (doseq [[gap hit?] [[(- poco/sword-reach 2) true] [(+ poco/sword-reach 3) false]]]
    (let [m (armed! (in-the-park! gap :right))]
      (harness/press! m :b) (harness/frames! m 16)
      (is (= (if hit? 1 3) (teenager-hp m)) (str gap " pixels away"))))
  (testing "and the picture agrees, to a couple of pixels"
    (let [[ox] (art/slash-places :right)
          tip (+ ox 8 (apply max (map second (art/slash-pieces :right 3))))]
      (is (<= (abs (- tip (+ 12 poco/sword-reach))) 3)))))

(defn- teenager-off-by!
  "A game with the sword (or the stick), facing `direction`, with the teenager standing still [dx dy] pixels from the player."
  [[dx dy] direction sword?]
  (let [m (in-the-park! 30 direction)
        {:keys [x y]} (first (:enemies (the park)))]
    (when sword? (armed! m))
    (harness/poke-at! m :enemy-dir 4)
    (harness/poke-at! m :enemy-timer 200)
    (harness/set-whole! m :player/x (- x dx))
    (harness/set-whole! m :player/y (- y dy))
    m))

(deftest the-sword-hits-all-the-way-round-the-front
  (let [ways {:right [1 0] :left [-1 0] :down [0 1] :up [0 -1]}
        hits (fn [off direction sword?]
               (let [m (teenager-off-by! off direction sword?)]
                 (harness/press! m :b) (harness/frames! m 16)
                 (- 3 (teenager-hp m))))]
    (doseq [direction art/directions
            :let [[fx fy] (ways direction)
                  ;; so far in front, and so far to the side
                  off (fn [front side] [(+ (* fx front) (* fy side)) (+ (* fy front) (* fx side))])]]
      (doseq [[front side] [[20 0] [18 14] [18 -14]]]
        (is (= poco/sword-damage (hits (off front side) direction true))
            (str "facing " direction ", " front " in front and " side " to the side: once, not at every stage")))
      (is (zero? (hits (off 18 14) direction false)) "the stick only hits what's straight ahead")
      (is (zero? (hits (off -20 0) direction true)) "and nobody behind"))))

(defn- below-the-pickup!
  "In the house, three blocks below where the item lies, facing up, in line with it."
  [m]
  (let [[c r] (:at (:pickup (the house)))]
    (go-to! m house (+ (* 16 c) 1) (* 16 (+ r 3)))
    (harness/poke-at! m :facing (.indexOf art/directions :up))
    m))

(deftest an-item-lying-about-can-be-picked-up
  (let [m (below-the-pickup! (game))
        item (:item (:pickup (the house)))
        bit (bit-shift-left 1 (first (keep-indexed (fn [i {:keys [id]}] (when (= id item) i)) items/items)))]
    (is (zero? (bit-and bit (harness/peek-at m :items))) "not yet")
    (walk! m :up 70)
    (harness/frames! m 4)
    (is (pos? (bit-and bit (harness/peek-at m :items))) "the item is the player's")
    (is (= :talk (harness/state m)) "and the game says so")
    (is (= (talk/number [:found item]) (harness/peek-at m :message)))
    (finish-talking! m)
    (is (= :screen (harness/state m)) "A goes back to the game")
    (testing "it stays gone"
      (walk! m :down 20)
      (walk! m :up 20)
      (is (pos? (bit-and bit (harness/peek-at m :items))))
      (is (= :screen (harness/state m)) "and doesn't say so again"))))

(deftest ron-can-be-talked-to
  (let [m (below-the-pickup! (game))
        {:keys [x y]} (first (:npcs (the house)))]
    (walk! m :up 70)                                ; picks up the sword (if that's what's there)
    (finish-talking! m)
    (walk! m :up 60)                                ; ...and walks into him
    (let [[_ y1] (harness/where m :player)]
      (is (> y1 y) "he's in the way: the player's feet stop below his")
      (is (< y1 (+ y 40)) "but only just"))
    (is (= :up (facing m)))
    (testing "A talks to him, and A closes the box"
      (harness/press! m :a)
      (harness/frames! m 3)
      (is (= :talk (harness/state m)))
      (is (= (talk/number [:npc house :ron]) (harness/peek-at m :message)))
      (finish-talking! m)
      (is (= :screen (harness/state m))))
    (testing "from further away, A does nothing"
      (walk! m :down 20)
      (harness/hold! m :up) (harness/frame! m) (harness/hold! m)
      (harness/press! m :a)
      (harness/frames! m 3)
      (is (= :screen (harness/state m))))))

(defn- sign-block
  "The column and row of the first sign block (S) in screen `screen-name`."
  [screen-name]
  (first (for [[r row] (map-indexed vector (:rows (the screen-name)))
               [c ch] (map-indexed vector row)
               :when (= \S ch)]
           [c r])))

(deftest a-sign-can-be-read
  (let [m (game)
        [c r] (sign-block home)]
    (harness/press! m :a)
    (harness/frames! m 3)
    (is (= :screen (harness/state m)) "A with nothing in front of you does nothing")
    ;; standing above the sign (a block up and a little more), facing down
    (go-to! m home (+ (* 16 c) 1) (- (* 16 r) 32))
    (harness/poke-at! m :facing (.indexOf art/directions :down))
    (harness/press! m :a)
    (harness/frames! m 3)
    (is (= :talk (harness/state m)) "facing the sign, A reads it")
    (is (= (talk/number [:sign home]) (harness/peek-at m :message)))
    (let [at (harness/where m :player)]
      (walk! m :up 10)
      (is (= at (harness/where m :player)) "no walking while reading"))
    (harness/press! m :b)
    (harness/frames! m 12)
    (is (= :talk (harness/state m)) "B finishes the words")
    (harness/press! m :b)
    (harness/frames! m 3)
    (is (= :screen (harness/state m)) "and then closes the box")
    (is (= home (screen m)))))

(deftest swinging-the-stick
  (testing "without the stick, B does nothing"
    (let [m (game)]
      (harness/press! m :b)
      (is (zero? (pose m)))))
  (testing "with it, B swings it at once, and the player stands still until it's done"
    (let [m (doto (game) (harness/poke-at! :items 2r1111) (harness/poke-at! :hearts 99))
          start (harness/where m :player)
          poses-in (fn [n] (loop [n n seen []]
                             (if (zero? n) seen (do (harness/frame! m) (recur (dec n) (conj seen (pose m)))))))]
      (harness/hold! m :b :right)
      (is (= (concat (repeat poco/raise-frames 5) (repeat (- poco/swing-frames poco/raise-frames) 6)) (poses-in poco/swing-frames))
          "up, and down")
      (is (= start (harness/where m :player)) "it didn't walk, though right was held")
      (testing "still holding B, the weapon's held up, over the walk's legs"
        (harness/frames! m 2)
        (let [seen (poses-in 24)]
          (is (every? #{5 7 8 9 10} seen) "poses 7 to 10 (or 5, for a moment)")
          (is (<= 3 (count (set seen))) "the legs move")
          (is (> (first (harness/where m :player)) (first start)) "and it walks")))
      (testing "and they go on facing the same way"
        (harness/hold! m :b :up)
        (harness/frames! m 10)
        (is (= (.indexOf art/directions :right) (harness/peek-at m :facing)))
        (is (< (second (harness/where m :player)) (second start)) "walking sideways"))
      (testing "letting go swings it again"
        (harness/hold! m)
        (harness/frame! m)
        (is (= poco/swing-frames (harness/peek-at m :swing)))
        (harness/frames! m (+ 2 poco/swing-frames))
        (is (zero? (pose m)) "standing again"))
      (testing "but not if it was only up for a moment"
        (harness/hold! m :b)
        (harness/frames! m (+ poco/swing-frames 4))
        (is (= 5 (pose m)))
        (harness/hold! m)
        (is (= [0] (distinct (poses-in 6)))))
      (testing "and they walk afterwards"
        (harness/hold! m :right)
        (let [at (harness/where m :player)]
          (harness/frames! m 4)
          (is (not= at (harness/where m :player))))))))

(deftest screens-have-palette-sets
  (testing "a block is colored by the palettes of the screen's set"
    (is (= 3 (:palette ((art/metatiles-in nil) :path))) "the brown path, in the world's fourth palette")
    (is (= 2 (:palette ((art/metatiles-in :streets) :road))) "the gray road: the streets' third")
    (is (nil? (:palette ((art/metatiles-in nil) :road))) "but the world has no gray palette")
    (is (= 3 (:palette ((art/metatiles-in :streets) :brick)) (:palette ((art/metatiles-in :indoors) :brick))
           (:palette ((art/metatiles-in nil) :brick))) "the brick is in the same place in all of them"))
  (testing "Jeff's end of the street has his house's palette in place of the road's, and the road is in it"
    (is (= :cedar-street (:palettes (the :oriole-west))))
    (is (= 2 (:palette ((art/metatiles-in :cedar-street) :cedar-road)) (:palette ((art/metatiles-in :cedar-street) :jeffs-house/c0r0))))
    (is (= (art/tile-set [:road]) (art/tile-set [:road :cedar-road])) "drawn with the same tiles"))
  (testing "a screen can't use a block its palettes don't have"
    (is (thrown-with-msg? js/Error #"screen's palettes"
                          (#'world/metatiles-for :test {:palettes :streets :rows ["~."]}))
        "water in a screen with no water palette")
    (is (thrown-with-msg? js/Error #"screen's palettes"
                          (#'world/metatiles-for :test {:rows ["R."]}))
        "a gray road in a screen with the world's palettes")
    (is (map? (#'world/metatiles-for :test {:palettes :streets :rows ["R.T"]})))))

(deftest left-is-right-mirrored
  (is (= (dissoc (art/poses :right) :flip?) (dissoc (art/poses :left) :flip?)))
  (is (:flip? (art/poses :left)))
  (is (not (:flip? (art/poses :right)))))

(deftest the-path-has-edges
  (let [ids (fn [& rows] (mapv #(mapv world/legend %) (#'world/with-edges rows)))
        pixels (into {} (map (juxt :id :pixels)) (:metatiles art/background))
        green (fn [id [x y]] (= \. (get-in (pixels id) [y x])))
        corners [[0 0] [15 0] [0 15] [15 15]]]
    (testing "path on every side is plain path, and past the side of the screen it goes on"
      (is (every? (partial = :path) (flatten (ids "===" "===" "===")))))
    (testing "on its own it's round: grass in the corners, dirt in the middle"
      (let [id (get-in (ids "...." "..=." "....") [1 2])]
        (is (every? #(green id %) corners))
        (is (not (green id [8 8])))))
    (testing "a trail has grass on both sides, and none across it"
      (let [id (get-in (ids "..=." "..=." "..=.") [1 2])]
        (is (green id [0 8])) (is (green id [15 8]))
        (is (not (green id [8 0]))) (is (not (green id [8 15])))))
    (testing "round the inside of a bend, only the corner is grass"
      (let [id (get-in (ids "==." "===" "===") [1 1])]
        (is (= [false true false false] (mapv #(green id %) corners)))
        (is (not (green id [8 0])))))
    (testing "it runs into what it joins (a road), and not into a tree"
      (let [id (get-in (ids "TTT" "T=T" "RRR") [1 1])]
        (is (green id [8 0]))
        (is (not (green id [8 15])))))
    (testing "every number of neighbors has a block"
      (is (= 47 (count (filter #(= :path (:edged %)) (:metatiles art/background)))))
      (doseq [[area {:keys [blocks]}] world/areas]
        (is (<= (count blocks) 256) (str "a block's number is a byte: " area))))))

(deftest the-water-has-banks
  (let [ids (mapv #(mapv world/legend %) (#'world/with-edges ["....." ".~~~." ".~~~." ".~~~." "....."]))
        blocks (into {} (map (juxt :id identity)) (:metatiles art/background))]
    (is (= :water (get-in ids [2 2])) "open water in the middle")
    (is (= \. (get-in (blocks (get-in ids [1 1])) [:pixels 0 0])) "a round corner")
    (doseq [row (subvec ids 1 4), id (subvec row 1 4)]
      (is (= :solid (:kind (art/metatiles id))) (str id " can't be walked on")))))

(deftest a-tall-fir-is-all-there
  (doseq [[screen-name {:keys [rows]}] world/screens
          [r row] (map-indexed vector rows), [c ch] (map-indexed vector row)]
    (case (world/legend ch)
      :fir-top (is (= :fir-trunk (world/legend (get-in rows [(inc r) c]))) (str "no trunk under the fir at " [c r] " in " screen-name))
      :dark-fir-top (is (= :dark-fir-trunk (world/legend (get-in rows [(inc r) c]))) (str "no trunk under the dark fir at " [c r] " in " screen-name))
      :dark-fir-trunk (is (= :dark-fir-top (world/legend (get-in rows [(dec r) c]))) (str "no top on the dark fir at " [c r] " in " screen-name))
      :fir-trunk (is (= :fir-top (world/legend (get-in rows [(dec r) c]))) (str "no top on the fir at " [c r] " in " screen-name))
      nil)))

(deftest round-the-block-and-into-the-woods
  (testing "down the side road, along Prairie Avenue and back up to Oriole"
    (let [m (go-to! (game) :oriole-west 80 170)]
      (doseq [[button there] [[:down :prairie-west] [:down nil] [:right :prairie-centre] [:right :prairie-east]]]
        (if there
          (do (walk-out! m button 400) (is (= there (screen m))) (harness/frames! m 3))
          (walk! m button 90)))                             ; from the side road to the avenue
      (walk! m :right 80)
      (walk-out! m :up 400)
      (is (= :oriole-east (screen m)))))
  (testing "through the gap in the hedge, into the house on Prairie Avenue, and out"
    (let [m (go-to! (game) :prairie-centre 128 130)]
      (walk-out! m :up 200)
      (is (= :dans-house (screen m)))
      (harness/frames! m 3)
      (walk-out! m :down 200)
      (is (= :prairie-centre (screen m)))))
  (testing "but not through the hedge"
    (let [m (go-to! (game) :prairie-centre 180 130)]
      (walk! m :up 60)
      (is (= :prairie-centre (screen m)))
      (is (<= 128 (+ 26 (second (harness/where m :player)))) "their feet are still on the sidewalk")))
  (testing "into Honey and Milk, and out"
    (let [m (go-to! (game) :strip-mall 48 110)]
      (walk-out! m :up 200)
      (is (= :honey-and-milk (screen m)))
      (harness/frames! m 3)
      (walk-out! m :down 200)
      (is (= :strip-mall (screen m)))))
  (testing "from the field into the forest, on black, and back"
    (let [m (go-to! (game) :field-right 210 76)]
      (walk-out! m :right 200)
      (is (= :dark-forest (screen m)))
      (harness/frames! m 3)
      (is (= 0x0F (aget (:vram m) 0x3F00)) "the backdrop is black")
      (walk-out! m :left 200)
      (is (= :field-right (screen m)))
      (harness/frames! m 3)
      (is (= art/backdrop (aget (:vram m) 0x3F00)) "and green again"))))

(deftest the-menus-have-their-letters
  ;; a screen with a house in it puts the house's tiles over the menus'
  (let [with-house (first (for [[n s] world/screens :when (:pictures s)] n))
        m (go-to! (game) with-house 100 100)]
    (is (pos? (:tile-bank @(:mmc1 m))))
    (harness/press! m :start) (harness/frames! m 3)
    (is (= :items (harness/state m)))
    (is (zero? (:tile-bank @(:mmc1 m))) "the items screen")
    (harness/press! m :start) (harness/frames! m 3)
    (is (pos? (:tile-bank @(:mmc1 m))) "and back")
    (harness/press! m :select) (harness/frames! m 3)
    (is (= :title (harness/state m)))
    (is (= (get-in (poco/build) [:symbols :tiles/title-picture]) (:tile-bank @(:mmc1 m))) "the title has its own")
    (harness/press! m :start) (harness/frames! m 3)
    (is (zero? (:tile-bank @(:mmc1 m))) "where you choose a player")))

(defn- title-sprites
  "The sprites that are showing: [x y] of each."
  [m]
  (let [oam (fn [i field] (harness/peek-at m (+ (harness/address-of m :oam) (* 4 i) field)))]
    (for [i (range 64) :when (< (oam i 0) 0xEF)] [(oam i 3) (oam i 0)])))

(deftest the-title
  (let [m (harness/boot! (harness/console (poco/build)))
        video (fn [address n] (vec (for [i (range n)] (aget (:vram m) (+ address i)))))
        words #(video (+ 0x2000 (* 32 (second title/words-at)) (first title/words-at)) (count title/words))]
    (harness/frames! m 2)
    (is (= :title (harness/state m)))
    (testing "the picture, in its own colors"
      (is (= (screen/nametable title/screen-data) (video 0x2000 1024)))
      (is (<= (count title/tiles) 256))
      (is (= (drop 2 (take 16 title/colors)) (drop 2 (video 0x3F00 16))) "(all but the one that gleams)")
      (is (= (map :colors choose/players) (map #(video (+ 0x3F11 (* 4 %)) 3) (range 4)))))
    (testing "the players walk in from the right, never half at one side and half at the other"
      (is (empty? (title-sprites m)) "nobody's there yet")
      (dotimes [_ title/way-in]
        (harness/frames! m 1)
        ;; (the 8 pixels at the left don't show sprites)
        (is (not-any? (fn [[x _]] (< 0 x 60)) (title-sprites m))))
      (harness/frames! m 2)
      (is (= (set (mapcat (fn [x] [x (+ x 8)]) title/player-xs)) (set (map first (title-sprites m)))) "and stop in their places")
      (is (= 32 (count (title-sprites m)))))
    (testing "PRESS START blinks"
      (is (= #{title/with-words title/without-words}
             (set (for [_ (range 70)] (do (harness/frames! m 1) (words)))))))
    (testing "Start goes on, and sprites show right to the left edge again"
      (harness/press! m :start) (harness/frames! m 3)
      (is (= :choose (harness/state m)))
      (is (= 0x1E (harness/peek-at m :rt/mask))))))

(deftest every-message-fits
  (is (= (count talk/messages) (count talk/starts)))
  (is (= (count talk/table) (reduce + (map (comp count talk/encode) talk/messages))))
  (is (every? #(= talk/the-end (nth talk/table (dec %))) (rest talk/starts)) "each ends where the next starts"))

(deftest the-window-has-a-comma-and-an-apostrophe
  (let [[i comma t apostrophe] (talk/letters "I,T'")]
    (is (= (font/encode "IT" (tileset/tile art/tiles :box-font)) [i t]))
    (is (= [comma apostrophe] (range (+ (tileset/tile art/tiles :box-font) (count font/characters)) (tileset/tile art/tiles :window))))))

(deftest words-are-wrapped
  (is (= ["IT IS DANGEROUS TO GO" "ALONE!"] (talk/wrap "IT IS DANGEROUS TO GO ALONE!")))
  (is (= [["A" "B" "C"] ["D"]] (talk/pages ["A" "B" "C" "D"])) "three lines to a page")
  (is (= [["A"] ["B"]] (talk/pages ["A" :page "B"])))
  (is (= [["A" "B"] ["TWENTY-FOUR LETTERS LONG" "OR MORE"]] (talk/pages ["A" "B" "TWENTY-FOUR LETTERS LONG OR MORE"]))
      "a sentence isn't split between pages if it can fit in one")
  (is (thrown-with-msg? js/Error #"longer than a line" (talk/wrap "ABCDEFGHIJKLMNOPQRSTUVWXYZ")))
  (is (thrown-with-msg? js/Error #"letters too long" (talk/encode {:id :x :says (repeat 12 "TWENTY-FOUR LETTERS LONG")}))))

(defn- talking-to-ron! []
  (let [{:keys [x y]} (first (:npcs (the house)))
        m (go-to! (doto (game) (harness/poke-at! :items 2r111111)) house x (+ y 8))]
    (harness/poke-at! m :facing (.indexOf art/directions :up))
    (harness/press! m :a) (harness/frames! m 3)
    m))

(deftest the-window
  (testing "the words are typed out, under the speaker's name"
    (let [m (talking-to-ron!)
          [title line] (do (harness/frames! m 10) (window-rows m))]
      (is (= :talk (harness/state m)))
      (is (str/starts-with? title "RON ") title)
      (is (< 2 (count line) 10) line)
      (harness/frames! m 120)
      (is (= ["IT IS DANGEROUS TO GO" "ALONE!" "TAKE THE SWORD."] (rest (window-rows m))))
      (is (= 2 (harness/peek-at m :say-doing)) "and it waits")
      (harness/frames! m 60)
      (is (= :talk (harness/state m)))
      (harness/press! m :a) (harness/frames! m 3)
      (is (= :screen (harness/state m)))))
  (testing "A finishes the page"
    (let [m (talking-to-ron!)]
      (harness/press! m :a) (harness/frames! m 10)
      (is (= "TAKE THE SWORD." (last (window-rows m))))
      (is (= :talk (harness/state m)))))
  (testing "more than a page: it's wiped, and goes on"
    (let [m (talking-to-ron!)
          boxed talk/letters
          words (concat (repeat talk/frame-width 0)
                        (boxed "ONE") [talk/new-line] (boxed "TWO") [talk/new-line] (boxed "THREE")
                        [talk/new-page] (boxed "FOUR") [talk/the-end])]
      (doseq [[i b] (map-indexed vector words)]
        (harness/poke-at! m (+ (harness/address-of m :screen-blocks) i) b))
      ;; (from the start again: a letter of what he really says may be there already)
      (harness/poke-at! m :say-at talk/frame-width)
      (harness/poke-at! m :say-col 0)
      (harness/frames! m 60)
      (is (= ["ONE" "TWO" "THREE"] (map #(subs % 0 (min (count %) 5)) (rest (window-rows m)))))
      (harness/press! m :a) (harness/frames! m 30)
      (is (= ["FOUR" "" ""] (rest (window-rows m))))
      (is (= :talk (harness/state m)))
      (harness/press! m :a) (harness/frames! m 3)
      (is (= :screen (harness/state m))))))

(deftest nobody-disappears-while-they-talk
  (let [sprites (fn [m] (set (for [i (range 64)
                                   :let [[y tile a x] (harness/bytes-at m (+ (harness/address-of m :oam) (* 4 i)) 4)]
                                   :when (not= 0xFF y)]
                               [x y tile a])))
        rows-under (fn [m] (let [top (harness/peek-at m :window)] [top (+ top 64)]))]
    (doseq [[screen {:keys [npcs]}] world/screens
            {:keys [x y kind] :as npc} npcs :when (talk/talks-of npc)
            [dir dx dy] [[:up 0 8] [:down 0 -8] [:left 12 0] [:right -12 0]]
            :let [m (go-to! (doto (game) (harness/poke-at! :items 2r111111)) screen (+ x dx) (+ y dy))]]
      (harness/poke-at! m :facing (.indexOf art/directions dir))
      (harness/press! m :a) (harness/frames! m 6)
      (is (= :talk (harness/state m)) (str kind " can be talked to facing " dir))
      (when (= :talk (harness/state m))
        (let [[top bottom] (rows-under m)
              seen (sprites m)]
          (is (every? (fn [[tile px py attributes]] (seen [(+ x px) (+ y py) tile attributes])) (art/character-pieces kind))
              (str kind " is there, talked to from the other side of " dir))
          (is (not-any? (fn [[_ sy]] (< (- top 8) sy bottom)) seen) (str "nobody's over the window: " kind dir)))))))

(deftest the-map-has-no-mistakes
  ;; poco.check says in words what's wrong with the map (`clojure -T:build check` prints the same)
  (doseq [problem (check/problems)]
    (is false problem)))

(defn- free-block?
  "Is the block drawn as `ch` one the player can stand in?"
  [ch]
  (not (#{:solid :sign} (get-in art/metatiles [(get world/legend ch) :kind] :empty))))

(deftest the-top-of-a-screen-is-a-wall-except-at-its-gap
  (let [rows (vec (:rows (the home)))
        top (second rows)   ; (the first is the bar)
        clear-below? (fn [c] (every? #(free-block? (get-in rows [% c])) [2]))   ; open ground under it, to stand in
        gap (first (keep-indexed (fn [c ch] (when (and (free-block? ch) (clear-below? c)) c)) top))
        wall (first (keep-indexed (fn [c ch] (when (and (not (free-block? ch)) (clear-below? c)) c)) top))]
    (is (some? gap) "(this test wants a gap in the top of the start screen, with open ground under it)")
    (is (some? wall) "(and a wall in the top row, with open ground under it)")
    (let [m (go-to! (game) home (* 16 wall) 16)]
      (walk! m :up 120)
      (is (= home (screen m)) "walking up in the trees")
      (is (let [y (second (harness/where m :player))] (or (< y 20) (> y 240))) "...but right up to them (a little off the top of the screen)"))
    (let [m (go-to! (game) home (* 16 gap) 16)]
      (walk-out! m :up 200)
      (harness/frames! m 3)
      (is (= (get-in (the home) [:exits :up]) (screen m)) "through the gap"))))

(deftest the-player-slides-round-a-corner
  (let [rows (:rows (the home))
        kind (fn [c r] (get-in art/metatiles [(get world/legend (get-in (vec rows) [r c])) :kind] :empty))
        free? (fn [c r] (not (#{:solid :sign} (kind c r))))
        ;; a solid block with room to its left and above it
        [c r] (first (for [r (range 2 15), c (range 1 15)
                           :when (and (not (free? c r)) (free? (dec c) r) (free? (dec c) (dec r)) (free? c (dec r)))]
                       [c r]))
        m (game)
        x0 (- (* 16 c) 20)
        y0 (- (* 16 r) 28)]                      ; its feet's bottom corner clips the block by 3 pixels
    (is (some? c) "(this test wants a solid block with free blocks to its left and above it)")
    (go-to! m home x0 y0)
    (walk! m :right 40)
    (let [[x y] (harness/where m :player)]
      (is (> x (+ x0 20)) "slid past instead of sticking")
      (is (< y y0) "nudged up to clear it"))))

(defn- selected [m] (harness/peek-at m :selected))

(defn- open-items [m]
  (harness/press! m :start)
  (harness/frames! m 3)
  m)

(deftest select-goes-back-to-the-title
  (let [m (game)]
    (harness/press! m :select)
    (harness/frames! m 3)
    (is (= :title (harness/state m)))))

(defn- choosing
  "The screen where you choose a player."
  []
  (let [m (harness/boot! (harness/console (poco/build)))]
    (harness/frames! m 2)
    (harness/press! m :start) (harness/frames! m 3)
    m))

(defn- who [m] (:id (nth choose/players (harness/peek-at m :who))))

(defn- sprite-palette
  "The three colors of sprite palette `slot` in the PPU."
  [m slot]
  (mapv #(aget (:vram m) (+ 0x3F11 (* 4 slot) %)) (range 3)))

(defn- arrow-x
  "The left of the arrow: where its first tile is."
  [m]
  (let [tile (tileset/tile art/sprite-tiles :arrow)
        oam (fn [i field] (harness/peek-at m (+ (harness/address-of m :oam) (* 4 i) field)))]
    (first (for [i (range 64) :when (and (= tile (oam i 1)) (zero? (bit-and 0x40 (oam i 2))) (< (oam i 0) 240))] (oam i 3)))))

(deftest choosing-a-player
  (let [m (choosing)]
    (is (= :choose (harness/state m)))
    (is (= (screen/nametable choose/screen-data) (vec (for [i (range 1024)] (aget (:vram m) (+ 0x2000 i))))) "the curtain and the names")
    (is (= (map :colors choose/players) (map #(sprite-palette m %) (range 4))) "each player in their own colors")
    (testing "the arrow goes along them, and round"
      (is (= [:dan (first choose/player-xs)] [(who m) (arrow-x m)]))
      (doseq [[button expected] [[:right :brent] [:right :jeff] [:right :tyler] [:right :dan] [:left :tyler] [:left :jeff]]]
        (harness/press! m button) (harness/frames! m 2)
        (is (= expected (who m)))
        (is (= (nth choose/player-xs (harness/peek-at m :who)) (arrow-x m)))))
    (testing "B goes back to the title, and it remembers"
      (harness/press! m :b) (harness/frames! m 3)
      (is (= :title (harness/state m)))
      (harness/press! m :start) (harness/frames! m 3)
      (is (= [:choose :jeff] [(harness/state m) (who m)])))))

(deftest whoever-is-chosen-is-played
  (doseq [[n {:keys [id colors]}] (map-indexed vector choose/players)
          :let [m (choosing)]]
    (dotimes [_ n] (harness/press! m :right) (harness/frames! m 2))
    (harness/press! m (if (even? n) :start :a)) (harness/frames! m 3)
    (is (= [:screen id] [(harness/state m) (who m)]))
    (let [right? #(= [colors (vec (second (:palettes art/art)))] [(sprite-palette m 0) (sprite-palette m 1)])]
      (is (right?) (str id " has their colors, and the hearts have theirs"))
      (testing "everywhere"
        (doseq [s [park house :dans-house :dark-forest]]
          (go-to! m s 100 100)
          (is (right?) (str id " in " s)))
        (harness/poke-at! m :rt/next 4) (harness/frames! m 3)
        (is (= :cave (harness/state m)))
        (is (right?) (str id " in the cave"))))))

(deftest the-player-starts-with-the-starting-items
  (let [m (game)]
    (is (= 2r1110 (harness/peek-at m :items)) "all but the stick")))

(deftest start-opens-the-items-screen-and-closes-it-again
  (let [m (game)
        at (harness/where m :player)]
    (open-items m)
    (is (= :items (harness/state m)))
    (harness/press! m :start)
    (harness/frames! m 3)
    (is (= at (harness/where m :player)) "the player's still where they were")
    (open-items m)
    (harness/press! m :b)
    (harness/frames! m 3)
    (is (= :screen (harness/state m)) "B closes it too")))

(deftest the-cursor-moves-round-the-slots
  (let [m (open-items (game))]
    (is (zero? (selected m)))
    (harness/press! m :right) (is (= 1 (selected m)))
    (harness/press! m :right) (harness/press! m :right) (is (= 3 (selected m)))
    (harness/press! m :right) (is (zero? (selected m)) "round the right side to the left")
    (harness/press! m :left) (is (= 3 (selected m)) "and back")
    (harness/press! m :down) (is (= 7 (selected m)) "the second row")
    (harness/press! m :up) (is (= 3 (selected m)))
    (harness/press! m :up) (is (= 7 (selected m)) "two rows, so up wraps round too")))

(deftest the-cursor-is-drawn-round-the-selected-slot
  (let [m (open-items (game))
        oam (harness/address-of m :oam)
        corner #(mapv (fn [k] (harness/peek-at m (+ oam (* 4 %) k))) [0 3])]
    ;; (it blinks: when it's off, the first sprites are the hearts)
    (is (some (fn [_] (harness/frame! m) (= (reverse (menu/slot-pixels 0)) (corner 0))) (range 40))
        "its top left corner is at the slot's top left")
    (harness/press! m :right)
    (is (some (fn [_] (harness/frame! m) (= (reverse (menu/slot-pixels 1)) (corner 0))) (range 40))
        "and it moves to the next")))

(defn- queued-line
  "The tiles of the line of words the game last queued, from `from` in the
  queue: [address-high address-low count tile...]."
  [m from]
  (let [q (harness/address-of m :video-queue)
        at #(harness/peek-at m (+ q %))
        n (at (+ from 2))]
    {:address (+ (* 256 (at from)) (at (inc from)))
     :tiles (mapv #(at (+ from 3 %)) (range n))}))

(defn- spelled [words]
  (menu/line words))

(deftest the-words-are-for-the-selected-item
  (let [m (doto (game) (harness/poke-at! :items 2r1111) (harness/poke-at! :hearts 99))
        _ (open-items m)]
    (testing "the first item's name and what it says, in the two rows"
      (is (= (spelled "STICK") (:tiles (queued-line m 0))))
      (is (= (spelled "FOR POKING THINGS.") (:tiles (queued-line m 31)))))
    (harness/press! m :right)
    (is (= (spelled "BASEBALL BAT") (:tiles (queued-line m 0))))
    (is (= (spelled "SWING IT AT TEENAGERS.") (:tiles (queued-line m 31))))
    (testing "the words go to the right place on the screen"
      (is (= 0x2282 (:address (queued-line m 0))) "tile row 20, column 2 is $2000 + 20*32 + 2")
      (is (= 0x22C2 (:address (queued-line m 31)))))
    (testing "a slot with no item says ?????"
      (harness/press! m :down)
      (is (= (spelled "?????") (:tiles (queued-line m 0))))
      (is (= (spelled "") (:tiles (queued-line m 31)))))))

(defn- item-number [id] (first (keep-indexed (fn [i item] (when (= id (:id item)) i)) items/items)))

(deftest eating-the-pizza-restores-a-heart
  (let [pizza (item-number :pizza)
        bit (bit-shift-left 1 pizza)
        has? (fn [m] (pos? (bit-and bit (harness/peek-at m :items))))
        hungry (fn [hearts selected]
                 (let [m (open-items (doto (game) (harness/poke-at! :hearts hearts)))]
                   (harness/poke-at! m :selected selected)
                   (harness/press! m :a) (harness/frames! m 3)
                   m))]
    (testing "with a heart lost, A on the pizza gives it back, and the slice is gone"
      (let [m (hungry 1 pizza)]
        (is (= 2 (harness/peek-at m :hearts)))
        (is (not (has? m)))
        (is (= 2r1010 (harness/peek-at m :items)) "and nothing else is")
        (is (= :items (harness/state m)) "still on the items screen")
        (testing "so there's no eating it twice"
          (harness/press! m :a) (harness/frames! m 3)
          (is (= 2 (harness/peek-at m :hearts))))))
    (testing "in good health, it's kept"
      (let [m (hungry poco/start-hearts pizza)]
        (is (= poco/start-hearts (harness/peek-at m :hearts)))
        (is (has? m))))
    (testing "a firecracker isn't food"
      (let [m (hungry 1 (item-number :firecracker))]
        (is (= 1 (harness/peek-at m :hearts)))
        (is (= 2r1110 (harness/peek-at m :items)))))))

(deftest theres-always-another-slice-at-home
  (let [bit (bit-shift-left 1 (item-number :pizza))
        {[c r] :at} (:pickup (the :dans-house))
        ;; the floor two blocks further down has no pizza on it: what's the same as that is only floor
        four (fn [m r] (vec (for [y [0 1], x [0 1]] (aget (:vram m) (+ 0x2000 (* 64 r) (* 32 y) (* 2 c) x)))))
        there? (fn [m] (not= (four m r) (four m (+ r 2))))
        visit (fn [items]
                (go-to! (doto (game) (harness/poke-at! :items items)) :dans-house (* 16 c) (- (* 16 (+ r 3)) 28)))]
    (is (not (there? (visit bit))) "not while the player has one")
    (let [m (visit 0)]
      (is (there? m))
      (walk! m :up 40)
      (is (= bit (harness/peek-at m :items)) "walking onto it picks it up")
      (is (= :talk (harness/state m)))
      (finish-talking! m)
      (is (not (there? m)) "and it's off the floor"))))

(deftest furniture-is-in-the-way-and-a-rug-isnt
  (let [walked (fn [x y button]
                 (let [m (go-to! (game) :dans-house x y)
                       from (harness/where m :player)]
                   (walk! m button 30)
                   (is (= :dans-house (screen m)))
                   (not= from (harness/where m :player))))]
    (is (walked 168 100 :left) "on the rug")
    (is (not (walked 168 115 :down)) "into the back of the sofa")
    (is (not (walked 140 53 :up)) "into the bookcase")
    (is (not (walked 64 115 :down)) "into the kitchen table")))

(deftest the-friends-rooms-are-furnished
  (let [walked (fn [room x y button]
                 (let [m (go-to! (game) room x y)
                       from (harness/where m :player)]
                   (walk! m button 30)
                   (is (= room (screen m)))
                   (not= from (harness/where m :player))))]
    (is (not (walked :brents-house 88 52 :up)) "into the stereo")
    (is (walked :tylers-house 40 124 :right) "over the train set")
    (is (not (walked :tylers-house 200 124 :right)) "into the bookcase"))
  (testing "in colors of their own: the same tiles as Dan's, in the palette of the same number"
    (let [dans (art/metatiles-in :home)]
      (doseq [[room paper den] [[:brents-room :blue-paper :blue-den] [:tylers-room :green-paper :green-den] [:jeffs-room :tan-paper :red-den]]
              :let [theirs (art/metatiles-in room)]
              [id drawn-in theirs-is] [[:paper :home paper] [:sofa/c0r0 :den den]]]
        (is (= drawn-in (:palette-name (dans id))))
        (is (= theirs-is (:palette-name (theirs id))))
        (is (= (:palette (dans id)) (:palette (theirs id))) (str room id))))))

(defn- talk-to!
  "Walk up to someone in a screen and press A. Returns [the name on the window, what's on its first page]."
  [m screen kind]
  (let [{:keys [x y]} (first (filter #(= kind (:kind %)) (:npcs (the screen))))]
    (go-to! m screen x (+ y 8))
    (harness/poke-at! m :facing (.indexOf art/directions :up))
    (harness/press! m :a) (harness/frames! m 160)
    (let [[title & words] (window-rows m)]
      [(first (str/split title #" ")) (str/join " " (remove empty? words))])))

(defn- story [m] (set (for [[i fact] (map-indexed vector story/facts)
                            :when (bit-test (harness/peek-at m :story) i)]
                        fact)))

(deftest the-milk-errand
  (let [m (game)
        milk (bit-shift-left 1 (item-number :milk))
        has-milk? (fn [] (not (zero? (bit-and milk (harness/peek-at m :items)))))
        room (fn [] (harness/peek-at m :heart-room))
        hears (fn [screen kind who words]
                (let [[title said] (talk-to! m screen kind)]
                  (is (= who title))
                  (is (str/starts-with? said words) said))
                (finish-talking! m)
                (is (= :screen (harness/state m))))]
    (is (= #{} (story m)))
    (hears :dans-house :bruno "DAD" "YOUR MOM'S LOOKING FOR YOU.")
    (hears :honey-and-milk :shopkeeper "SHOPKEEPER" "PIZZA IS 3 COINS.")
    (hears :dans-house :denise "MOM" "WE'RE OUT OF MILK!")
    (is (= #{:asked-for-milk} (story m)))
    (hears :dans-house :denise "MOM" "DID YOU GET THE MILK?")
    (hears :dans-house :bruno "DAD" "BE HOME BEFORE")
    (hears :honey-and-milk :shopkeeper "SHOPKEEPER" "MILK FOR YOUR MOM?")
    (testing "buying it, and bringing it home"
      (harness/poke-at! m (inc (harness/address-of m :coin-digits)) 7)
      (harness/poke-at! m :hearts 1)
      (let [[c r] (:at (first (filter #(= :milk (:item %)) (:wares (the :honey-and-milk)))))]
        (go-to! m :honey-and-milk (* 16 c) (- (* 16 (inc r)) 24))
        (harness/poke-at! m :facing (.indexOf art/directions :up))
        (harness/press! m :a) (harness/frames! m 3)
        (finish-talking! m))
      (is (has-milk?))
      (is (= poco/start-hearts (room)))
      (hears :dans-house :denise "MOM" "OH, YOU GOT THE MILK!")
      (is (not (has-milk?)) "she has it now")
      (is (= #{:asked-for-milk :brought-milk} (story m)))
      (is (= (inc poco/start-hearts) (room) (harness/peek-at m :hearts)) "one more heart, and all of them full"))
    (testing "only once"
      (harness/poke-at! m :items (bit-or milk (harness/peek-at m :items)))
      (hears :dans-house :denise "MOM" "THANKS AGAIN FOR THE MILK.")
      (is (has-milk?) "another carton is the player's to keep")
      (is (= (inc poco/start-hearts) (room)))
      (hears :honey-and-milk :shopkeeper "SHOPKEEPER" "PIZZA IS 3 COINS."))
    (testing "a new game starts the story again"
      (harness/press! m :select) (harness/frames! m 3)
      (start! m)
      (is (= #{} (story m)))
      (is (= poco/start-hearts (room) (harness/peek-at m :hearts))))))

(deftest milk-before-shes-asked
  (let [m (doto (game) (harness/poke-at! :items (bit-shift-left 1 (item-number :milk))))]
    (is (= "MOM" (first (talk-to! m :dans-house :denise))))
    (is (= #{:asked-for-milk :brought-milk} (story m)) "she takes it, and doesn't ask after")))

(deftest honey-and-milk
  (let [{:keys [wares npcs]} (the :honey-and-milk)
        bit (fn [id] (bit-shift-left 1 (item-number id)))
        coins (fn [m] [(harness/peek-at m :coin-digits) (harness/peek-at m (inc (harness/address-of m :coin-digits)))])
        ;; in the shop with `[tens ones]` coins and `items`, facing the thing for sale (just below it), and A pressed
        ask (fn [item [tens ones] items]
              (let [[c r] (:at (first (filter #(= item (:item %)) wares)))
                    m (go-to! (doto (game) (harness/poke-at! :items items)) :honey-and-milk (* 16 c) (- (* 16 (inc r)) 24))]
                (harness/poke-at! m :coin-digits tens)
                (harness/poke-at! m (inc (harness/address-of m :coin-digits)) ones)
                (harness/poke-at! m :facing (.indexOf art/directions :up))
                (harness/press! m :a) (harness/frames! m 3)
                m))
        says (fn [m] (:id (nth talk/messages (harness/peek-at m :message))))]
    (testing "with the coins, it's theirs"
      (let [m (ask :pizza [0 5] 0)]
        (is (= :talk (harness/state m)))
        (is (= [:found :pizza] (says m)))
        (is (= (bit :pizza) (harness/peek-at m :items)))
        (is (= [0 2] (coins m)))))
    (testing "the price can come out of the tens, and be all they have"
      (is (= [0 6] (coins (ask :milk [1 2] 0))))
      (is (= [0 0] (coins (ask :milk [0 6] 0))))
      (is (= [1 0] (coins (ask :milk [1 6] 0)))))
    (testing "without enough, nothing changes hands"
      (let [m (ask :milk [0 5] 0)]
        (is (= [:price :honey-and-milk :milk] (says m)))
        (is (zero? (harness/peek-at m :items)))
        (is (= [0 5] (coins m)))))
    (testing "one of each is all they can carry"
      (let [m (ask :pizza [0 9] (bit :pizza))]
        (is (= [:have-one] (says m)))
        (is (= [0 9] (coins m)))))
    (testing "the shopkeeper says what things cost"
      (let [{:keys [x y]} (first npcs)
            m (go-to! (game) :honey-and-milk x (+ y 12))]
        (harness/poke-at! m :facing (.indexOf art/directions :up))
        (walk! m :up 10)
        (harness/press! m :a) (harness/frames! m 3)
        (is (= [:npc :honey-and-milk :shopkeeper 1] (says m)))
        (doseq [{:keys [price]} wares]
          (is (some #(re-find (re-pattern (str "\\b" price "\\b")) %) (:says (last (:talks (first npcs))))) (str "the price " price)))))
    (testing "milk is good for every heart"
      (let [m (open-items (doto (game) (harness/poke-at! :hearts 1) (harness/poke-at! :items (bit :milk))))]
        (harness/poke-at! m :selected (item-number :milk))
        (harness/press! m :a) (harness/frames! m 3)
        (is (= poco/start-hearts (harness/peek-at m :hearts)))
        (is (zero? (harness/peek-at m :items)))))))

(deftest only-items-the-player-has-have-words
  (let [m (open-items (game))]
    (harness/poke-at! m :items 2r1101)    ; no bat
    (harness/press! m :right)
    (is (= (spelled "?????") (:tiles (queued-line m 0))) "the bat isn't there")
    (harness/press! m :right)
    (is (= (spelled "PIZZA SLICE") (:tiles (queued-line m 0))))))

(defn- teenager-at [m]
  [(harness/peek-at m :enemy-x) (harness/peek-at m :enemy-y)])

(defn- block-at
  "The character in the park's map under the pixel [x y]."
  [[x y]]
  (get-in (vec (:rows (the park))) [(quot y 16) (quot x 16)]))

(deftest a-beaten-teenager-leaves-a-coin
  (let [m (in-the-park! 4 :right)
        coins (fn [] (+ (* 10 (harness/peek-at m :coin-digits)) (harness/peek-at m (inc (harness/address-of m :coin-digits)))))
        coin-sprites (fn []
                       (let [first-tile (tileset/tile art/sprite-tiles :coin)]
                         (for [i (range 64)
                               :let [[y tile _ x] (harness/bytes-at m (+ (harness/address-of m :oam) (* 4 i)) 4)]
                               :when (and (not= 0xFF y) (<= first-tile tile (inc first-tile)))]
                           [x y])))
        away (fn [] (harness/set-whole! m :player/x 8) (harness/frames! m 2))]
    (is (empty? (coin-sprites)) "nothing while he's standing")
    (dotimes [_ 3] (harness/press! m :b) (harness/frames! m 24))
    (away)
    (harness/frames! m 20)
    (is (zero? (teenager-hp m)))
    (is (= 2 (count (coin-sprites))) "a coin, two sprites high")
    (is (zero? (coins)) "which isn't the player's yet")
    (testing "it waits, if they leave and come back"
      (let [[x y] (teenager-at m)]
        (go-to! m home 24 128)
        (is (empty? (coin-sprites)))
        (go-to! m park 8 100)
        (is (= 2 (count (coin-sprites))))
        (testing "walking onto it picks it up, once"
          (harness/set-whole! m :player/x x)
          (harness/set-whole! m :player/y y)
          (harness/frames! m 30)
          (is (= 1 (coins)))
          (is (empty? (coin-sprites))))))))

(deftest the-teenager-wanders
  (let [m (doto (game) (harness/poke-at! :items 2r1111) (harness/poke-at! :hearts 99))
        start (first (:enemies (the park)))]
    (is (= [(:x start) (:y start)] (teenager-at m)) "he starts where the screen puts him")
    (go-to! m park 8 100)                                 ; out of his way, by the left gap
    (is (= park (screen m)))
    (testing "he moves, and keeps to the floor"
      (let [seen (atom #{})
            {:keys [left top right bottom]} poco/feet]
        (dotimes [_ 1500]
          (harness/frame! m)
          (let [[x y :as at] (teenager-at m)]
            (swap! seen conj at)
            (doseq [[dx dy] [[left top] [right top] [left bottom] [right bottom]]]
              (is (not (#{\T \~ \S} (block-at [(+ x dx) (+ y dy)]))) (str "in a wall at " at)))))
        (is (> (count @seen) 100) "he covers some ground")
        (is (> (count (set (map first @seen))) 20))
        (is (> (count (set (map second @seen))) 20))))))

(deftest the-teenager-is-stunned-when-hit
  (let [m (in-the-park! 4 :right)
        before (teenager-at m)]
    (harness/press! m :b)
    (harness/frames! m 14)
    (is (= 2 (teenager-hp m)))
    (let [stunned (set (for [_ (range 10)] (do (harness/frame! m) (teenager-at m))))]
      (is (= 1 (count stunned)) "he doesn't move while he flickers"))
    (is (some? before))))

(deftest the-teenager-stays-in-his-screen
  (let [m (game)
        before (teenager-at m)]
    (harness/frames! m 300)
    (is (= home (screen m)))
    (is (= before (teenager-at m)) "nobody's there to see him")))

(deftest the-teenager-doesnt-walk-through-the-player
  (let [m (doto (game) (harness/poke-at! :items 2r1111) (harness/poke-at! :hearts 99))
        [tx ty] (do (go-to! m park 8 100) (teenager-at m))]
    (harness/set-whole! m :player/x (- tx 11))
    (harness/set-whole! m :player/y ty)
    (dotimes [_ 600]
      (harness/frame! m)
      (let [[x y] (teenager-at m)
            [px py] (harness/where m :player)]
        (is (not (and (<= (Math/abs (- x px)) 9) (<= (Math/abs (- y py)) 5)))
            (str "feet apart: " [x y] [px py]))))))

(defn- near-the-teenager!
  "A game in the park, the player (30 pixels left, 10 up of the teenager),
  and the teenager doing `dir` (see :enemy-dir) for 60 frames."
  [dir]
  (let [m (doto (game) (harness/poke-at! :items 2r1111) (harness/poke-at! :hearts 99))
        [tx ty] (do (go-to! m park 8 100) (teenager-at m))]
    (harness/set-whole! m :player/x (- tx 30))
    (harness/set-whole! m :player/y (- ty 10))
    (harness/poke-at! m :enemy-dir dir)
    (harness/poke-at! m :enemy-timer 60)
    m))

(defn- distance-between [m]
  (let [[tx ty] (teenager-at m) [px py] (harness/where m :player)]
    (+ (Math/abs (- tx px)) (Math/abs (- ty py)))))

(deftest the-teenager-chases-and-flees
  (testing "chasing, he closes in (but never gets inside the player)"
    (let [m (near-the-teenager! 5)
          before (distance-between m)]
      (harness/frames! m 20)
      (is (< (distance-between m) (- before 10)))))
  (testing "fleeing, he gets away"
    (let [m (near-the-teenager! 6)
          before (distance-between m)]
      (harness/frames! m 20)
      (is (> (distance-between m) (+ before 10)))))
  (testing "when the player's close he thinks again and does one or the other; far away he wanders"
    (let [m (near-the-teenager! 4)]
      (harness/poke-at! m :enemy-timer 0)
      (harness/frame! m)
      (is (#{5 6} (harness/peek-at m :enemy-dir))))
    (let [m (near-the-teenager! 4)]
      (harness/set-whole! m :player/x 8)
      (harness/poke-at! m :enemy-timer 0)
      (harness/frame! m)
      (is (< (harness/peek-at m :enemy-dir) 5)))))

(defn- crowd-at
  "The park's teenager, and more like him in the park at `places`, numbered as poco.core/enemies are."
  [& places]
  (let [him (first (filter #(= park (:screen %)) poco/enemies))
        others (remove #(= park (:screen %)) poco/enemies)
        order (zipmap world/screen-names (range))]
    (vec (map-indexed #(assoc %2 :index %1)
                      (sort-by (comp order :screen)
                               (concat others (for [[x y] places] (assoc him :x x :y y))))))))

(defn- crowd
  "Entry `n` (from 0, in the park) of the enemies' list `k`."
  [m k n]
  (let [before (count (take-while #(not= park (:screen %)) poco/enemies))]
    (+ (harness/address-of m k) before n)))

(deftest beaten-teenagers-come-back
  (let [beaten (fn []
                 (let [m (in-the-park! 4 :right)]
                   (dotimes [_ 3] (harness/press! m :b) (harness/frames! m 24))
                   (is (zero? (teenager-hp m)))
                   (harness/set-whole! m :player/x 8)
                   m))
        timer (fn [m] (harness/peek-at m (crowd m :enemy-timer 0)))
        start ((juxt :x :y) (first (:enemies (the park))))]
    (testing "after a while, when nobody's looking"
      (let [m (beaten)
            t (timer m)]
        (is (<= (- poco/away-seconds 3) t poco/away-seconds))
        (harness/frames! m 128)
        (is (= (- t 2) (timer m)) "about a second a turn")
        (go-to! m home 24 128)
        (harness/poke-at! m (crowd m :enemy-timer 0) 2)
        (harness/frames! m 64)
        (is (zero? (teenager-hp m)) "not yet")
        (harness/frames! m 192)
        (is (= 3 (teenager-hp m)))
        (is (= start (teenager-at m)) "back where he started")))
    (testing "but never in front of the player"
      (let [m (beaten)]
        (harness/poke-at! m (crowd m :enemy-timer 0) 0)
        (harness/frames! m 200)
        (is (zero? (teenager-hp m)))
        (is (= 7 (harness/peek-at m (crowd m :enemy-dir 0))) "and his coin's still there")
        (go-to! m home 24 128)
        (harness/frames! m 70)
        (is (= 3 (teenager-hp m)) "once they've gone, he's back")))))

(deftest ninety-nine-coins-is-plenty
  (let [with-coins (fn [tens ones]
                     (let [m (in-the-park! 4 :right)
                           [x y] (teenager-at m)
                           digits (harness/address-of m :coin-digits)]
                       (harness/poke-at! m (crowd m :enemy-hp 0) 0)
                       (harness/poke-at! m (crowd m :enemy-dir 0) 7)
                       (harness/poke-at! m (crowd m :enemy-timer 0) 40)
                       (harness/poke-at! m digits tens)
                       (harness/poke-at! m (inc digits) ones)
                       (harness/set-whole! m :player/x x)
                       (harness/set-whole! m :player/y y)
                       (harness/frames! m 4)
                       (is (= 4 (harness/peek-at m (crowd m :enemy-dir 0))) "picked up")
                       [(harness/peek-at m digits) (harness/peek-at m (inc digits))]))]
    (is (= [9 9] (with-coins 9 8)))
    (is (= [9 9] (with-coins 9 9)) "it doesn't go round to 00")
    (is (= [3 0] (with-coins 2 9)))))

(deftest a-crowd-of-teenagers
  (let [places (for [i (range 5)] [(+ 48 (* 28 i)) 112])]
    (with-redefs [poco/enemies (apply crowd-at places)]
      (let [m (doto (game) (harness/poke-at! :items 2r1111) (harness/poke-at! :hearts 99))
            at (fn [n] [(harness/peek-at m (crowd m :enemy-x n)) (harness/peek-at m (crowd m :enemy-y n))])
            hp (fn [n] (harness/peek-at m (crowd m :enemy-hp n)))]
        (go-to! m park 8 100)
        (testing "each one starts in his own place, and they go their own ways"
          (dotimes [n 5]
            (harness/poke-at! m (crowd m :enemy-dir n) 4)
            (harness/poke-at! m (crowd m :enemy-timer n) 200)
            (harness/poke-at! m (crowd m :enemy-x n) (first (nth places n)))
            (harness/poke-at! m (crowd m :enemy-y n) 112))
          (harness/poke-at! m (crowd m :enemy-dir 4) 0)
          (harness/frames! m 10)
          (is (= (take 4 places) (map at (range 4))) "the ones standing still")
          (is (= [165 112] (at 4)) "and the one walking right, 5 pixels in 10 frames"))
        (testing "a swing hits the one in front of the player, and nobody else"
          (harness/set-whole! m :player/x (- (first (at 2)) 12))
          (harness/set-whole! m :player/y 112)
          (harness/poke-at! m :facing (.indexOf art/directions :right))
          (harness/poke-at! m :items 1)
          (harness/press! m :b)
          (harness/frames! m 14)
          (is (= [3 3 2 3 3] (map hp (range 5)))))
        (testing "out of hits, he's gone, and the others aren't"
          (harness/poke-at! m (crowd m :enemy-hp 2) 1)
          (harness/poke-at! m (crowd m :enemy-hurt 2) 0)
          (harness/press! m :b)
          (harness/frames! m 40)
          (is (= [3 3 0 3 3] (map hp (range 5)))))))))

(deftest everybody-starts-on-open-ground
  (is (empty? (:enemies (the home))) "nobody bothers you where the game starts")
  (let [{:keys [left top right bottom]} poco/feet]
    (doseq [[screen-name {:keys [rows enemies]}] world/screens
            {:keys [x y]} enemies
            [dx dy] [[left top] [right top] [left bottom] [right bottom]]
            :let [ch (get-in (vec rows) [(quot (+ y dy) 16) (quot (+ x dx) 16)])]]
      (is (nil? (:kind (art/metatiles (world/legend ch))))
          (str "the teenager at " [x y] " in " screen-name " is standing in " (pr-str ch))))))

(deftest too-big-a-crowd
  (with-redefs [poco/enemies (apply crowd-at (for [i (range 6)] [(+ 20 (* 28 i)) 112]))]
    (is (thrown-with-msg? js/Error #"people and enemies take 48 sprites" (poco/build)))))

(deftest a-world-with-no-enemies
  (with-redefs [poco/enemies []]
    (let [m (game)]
      (go-to! m park 8 100)
      (harness/frames! m 60)
      (is (= park (screen m)) "nothing to do, and nothing goes wrong"))))

(deftest sprites-and-background-have-their-own-tiles
  (let [chr (:chr (poco/build))
        tile (fn [table n] (vec (take 16 (drop (+ (* 4096 table) (* 16 n)) chr))))
        sprite-tiles (:tiles art/sprite-tiles)]
    (is (= (vec chr/blank) (tile 0 0)) "the background's tile 0 is blank")
    (is (= (vec (first (:tiles art/tiles))) (tile 0 0)))
    (is (= (vec (second sprite-tiles)) (tile 1 1)) "the sprites' tiles are in the second table")
    (is (= (vec (nth (:tiles art/tiles) 5)) (tile 0 5)))
    (is (<= (count (:tiles art/tiles)) 256))
    (is (<= (count sprite-tiles) 256))))

(deftest the-teenager-explodes
  (let [m (in-the-park! 4 :right)
        boom (fn [m] (harness/peek-at m :enemy-boom))
        sprites-drawn (fn [m]                 ; sprites in the oam that aren't hidden
                        (count (harness/sprites m)))]
    (dotimes [_ 2] (harness/press! m :b) (harness/frames! m 24))
    (is (= 1 (teenager-hp m)))
    (is (zero? (boom m)) "not yet")
    (harness/press! m :b)
    (harness/frames! m 1)                     ; the stick comes down as B is let go
    (is (zero? (teenager-hp m)))
    (is (pos? (boom m)) "out of hits: exploding")
    (let [seen (atom #{})]
      (dotimes [_ 20]
        (harness/frame! m)
        (swap! seen conj (boom m)))
      (is (contains? @seen 0) "it ends")
      (is (> (count @seen) 10) "it counts down"))
    (harness/frames! m 5)
    (is (zero? (boom m)))
    (is (= 0 (teenager-hp m)))
    (testing "the sprites of the explosion are drawn while it lasts, and gone after"
      (let [m (in-the-park! 4 :right)]
        (dotimes [_ 2] (harness/press! m :b) (harness/frames! m 24))
        (harness/press! m :b)
        (harness/frames! m 8)
        (let [during (sprites-drawn m)]
          (harness/frames! m 30)
          (is (< (sprites-drawn m) during)))))))

;; ---------------------------------------------------------------------------
;; Hearts and damage

(defn- hearts [m] (harness/peek-at m :hearts))

(defn- touching-the-teenager!
  "A game in the park, the player's feet just touching the teenager's, on his left."
  []
  (let [m (game)
        [tx ty] (do (go-to! m park 8 100) (teenager-at m))]
    (harness/poke-at! m :enemy-dir 4)        ; he stands still
    (harness/poke-at! m :enemy-timer 250)
    (harness/set-whole! m :player/x (- tx 10))
    (harness/set-whole! m :player/y ty)
    m))

(deftest the-player-starts-with-all-their-hearts
  (is (= poco/start-hearts (hearts (game)))))

(defn- heart-tiles
  "The tiles of the hearts drawn this frame (they're the sprites with a heart's tile)."
  [m]
  (let [oam (harness/address-of m :oam)
        full (tileset/tile art/sprite-tiles :heart)
        empty (tileset/tile art/sprite-tiles :heart-empty)]
    (vec (for [i (range 64)
               :let [tile (harness/peek-at m (+ oam (* 4 i) 1))]
               :when (and (#{full empty} tile) (not= 255 (harness/peek-at m (+ oam (* 4 i)))))]
           ({full :full empty :empty} tile)))))

(deftest hearts-are-drawn-full-then-empty
  (let [m (game)]
    (harness/frames! m 2)
    (is (= (vec (repeat poco/start-hearts :full)) (heart-tiles m)))
    (harness/poke-at! m :hearts 1)
    (harness/frames! m 2)
    (is (= (into [:full] (repeat (dec poco/start-hearts) :empty)) (heart-tiles m)))))

(deftest an-enemy-touching-the-player-takes-a-heart
  (let [m (touching-the-teenager!)]
    (harness/frames! m 2)
    (is (= (dec poco/start-hearts) (hearts m)))
    (testing "and then they can't be hurt for a while"
      (harness/frames! m (- poco/invincible-frames 10))
      (is (= (dec poco/start-hearts) (hearts m))))
    (testing "but can be after"
      (harness/frames! m 20)
      (is (= (- poco/start-hearts 2) (hearts m))))))

(deftest the-player-flickers-when-hurt
  (let [m (touching-the-teenager!)
        sprites-drawn #(count (for [i (range 64) :when (not= 255 (harness/peek-at m (+ (harness/address-of m :oam) (* 4 i))))] i))]
    (harness/frames! m 2)
    (is (= (count (art/pose-pieces :down 0))
           (apply - (let [counts (for [_ (range 16)] (do (harness/frame! m) (sprites-drawn)))]
                      [(apply max counts) (apply min counts)])))
        "the player's sprites come and go")))

(deftest a-stunned-enemy-doesnt-hurt
  (let [m (touching-the-teenager!)]
    (harness/poke-at! m :enemy-hurt 200)
    (harness/frames! m 20)
    (is (= poco/start-hearts (hearts m)))))

(deftest no-hearts-left-is-game-over
  (let [m (touching-the-teenager!)]
    (harness/poke-at! m :hearts 1)
    (harness/frames! m 3)
    (is (= :title (harness/state m)))
    (start! m)
    (is (= poco/start-hearts (hearts m)) "a new game has all the hearts again")))

(deftest it-is-an-mmc1-cartridge
  (let [{:keys [rom labels]} (poco/build)
        file (js/Uint8Array.from (clj->js rom))]
    (is (= {:mapper 1 :prg-banks 8 :chr-banks 8 :mirroring :vertical}
           (select-keys (nes-rom/parse-header file) [:mapper :prg-banks :chr-banks :mirroring])))
    (testing "the chip starts the game: RESET to the top of the main loop"
      (let [cart (cartridge/load file)
            ram (js/Uint8Array. 0x800)
            m (bare/machine [] 0 {:bus (fn [_]
                                            {:read (fn [a] (cond
                                                             (< a 0x2000) (aget ram (bit-and a 0x7FF))
                                                             (= a 0x2002) 0x80   ; always in vertical blank
                                                             :else (or (cartridge/cpu-read cart a) 0)))
                                             :write (fn [a v] (if (< a 0x2000)
                                                                (aset ram (bit-and a 0x7FF) v)
                                                                (cartridge/cpu-write! cart a v)))})})]
        (cpu/jump-to-reset-vector! (:cpu m))
        (is (= (:mmc1-reset labels) (bare/pc m)) "RESET goes to the cartridge's own routine first")
        (bare/run-until! m (:main labels) 1000000)
        (is (= (:main labels) (bare/pc m)) "...and on to the game's, up to the top of its main loop")
        (testing "copying a screen's blocks out of its bank, on the chip"
          (let [{:keys [symbols banks]} (poco/build)
                label (first (filter #(= "room" (namespace %)) (keys (:labels (first banks)))))
                from (get (:labels (first banks)) label)
                back 0x0300                              ; where the routine returns to: nothing is there
                cpu (:cpu m)
                poke16 (fn [at v] (aset ram at (bit-and v 0xFF)) (aset ram (inc at) (bit-shift-right v 8)))]
            (poke16 (get symbols :rt/pointer) from)
            (poke16 (get symbols :rt/cursor) 0x0400)
            (poke16 0x01FC (dec back))                   ; (RTS adds one)
            (cpu/set-registers! cpu {:pc (:copy-from-bank labels) :a (:number (first banks)) :x 240 :sp 0xFB})
            (bare/run-until! m back 10000)
            (is (= (vec (take 240 (drop (+ 16 (* 0x4000 (:number (first banks))) (- from 0x8000)) rom)))
                   (vec (for [i (range 240)] (aget ram (+ 0x400 i)))))
                "the first bytes of the screen are in RAM")))))))

(deftest a-screen-has-a-record
  (doseq [name world/screen-names]
    (is (= room/size (count (room/record name poco/enemies))) (str name)))
  (testing "arriving in a screen copies its record to :room"
    (let [m (game)]
      (doseq [name world/screen-names]
        (go-to! m name 100 100)
        (let [there (vec (for [i (range room/size)] (harness/peek-at m (+ (harness/address-of m :room) i))))]
          (is (= (room/record name poco/enemies) there) (str name))))))
  (testing "there's a limit to what fits in one"
    (with-redefs [world/screens [[:crowded {:doors (repeat 5 {:to :cave})}]]
                  world/screen-names [:crowded]]
      (is (thrown-with-msg? js/Error #"5 doors" (room/record :crowded []))))))

(deftest leaving-a-screen-is-the-last-thing-that-happens-in-it
  (let [m (go-to! (game) park 100 100)
        hearts (harness/peek-at m :hearts)]
    ;; where the player will arrive on the next screen is where the teenager is on this one
    (harness/poke-at! m :enemy-x 222)
    (harness/poke-at! m :enemy-y 130)
    (harness/poke-at! m :enemy-dir 4)
    (harness/poke-at! m :enemy-timer 250)
    (harness/set-whole! m :player/x 1)
    (harness/set-whole! m :player/y 130)
    (walk-out! m :left 60)
    (is (not= park (screen m)))
    (is (= hearts (harness/peek-at m :hearts)) "he can't hurt them on the way out")))

(deftest the-screens-are-kept-in-banks
  (let [{:keys [labels symbols banks prg]} (poco/build)
        screens (set (map first world/screens))]
    (is (seq banks) "the screens' data is in banks of its own")
    (is (= screens (set (for [{:keys [labels]} banks
                              label (keys labels)
                              :when (= "room" (namespace label))]
                          (keyword (name label)))))
        "every screen is in a bank")
    (is (some #(= :messages (:name %)) banks) "and so are the words")
    (is (every? #(< (get labels %) 0xC000) [:main :nmi]) "the main loop and NMI are in the first bank")
    (is (>= (get labels :copy-from-bank) 0xC000) "the routine that switches banks is in the last")
    (is (= #{:room :screen-blocks :screen-attrs :screen-solid}
           (set (filter #{:room :screen-blocks :screen-attrs :screen-solid} (keys symbols)))))))

;; ---------------------------------------------------------------------------
;; The cave

(defn- cave-x [m] (+ (harness/peek-at m (+ (harness/address-of m :cave/x) 1)) (* 256 (harness/peek-at m (+ (harness/address-of m :cave/x) 2)))))
(defn- cave-y [m] (harness/peek-at m (inc (harness/address-of m :cave/y))))
(defn- on-ground? [m] (pos? (harness/peek-at m :cave/on-ground)))
(defn- camera [m] (+ (harness/peek-at m :camera/x) (* 256 (harness/peek-at m (inc (harness/address-of m :camera/x))))))

(defn- put-in-cave!
  "Put the cave's player at pixel x, y on the level."
  [m x y]
  (harness/poke-at! m (inc (harness/address-of m :cave/x)) (bit-and x 0xFF) (bit-shift-right x 8))
  (harness/poke-at! m (inc (harness/address-of m :cave/y)) y))

(defn- in-the-cave-with-things
  "A game, started, and into the cave, with its coins and beetles."
  []
  (let [m (game)]
    (harness/poke-at! m :rt/next 4)
    (harness/frames! m 30)
    m))

(defn- in-the-cave
  "A game, started, and into the cave, which has nothing in it: no coins, no beetles."
  []
  (let [m (in-the-cave-with-things)]
    (doseq [i (range 24)] (harness/poke-at! m (+ (harness/address-of m :thing/type) i) 0))
    m))

(deftest the-hole-in-the-field-leads-to-the-cave
  (let [m (go-to! (game) :field-right 100 100)]
    (is (= :screen (harness/state m)))
    (harness/set-whole! m :player/x 18)
    (harness/set-whole! m :player/y 170)    ; feet in the hole
    (harness/frames! m 3)
    (is (= :cave (harness/state m)))))

(deftest the-cave-starts-on-its-floor
  (let [m (in-the-cave)]
    (is (= :cave (harness/state m)))
    (is (= (get (:symbols m) :tiles/cave) (:tile-bank @(:mmc1 m))) "drawn from its own tiles")
    (is (on-ground? m) "standing")
    (is (= [(:x cave/start) (:y cave/start)] [(cave-x m) (cave-y m)]) "at the start, not sinking into the floor")
    (is (= (first (:tiles (cave/metatiles :rock)))
           (aget (:vram m) (+ 0x2000 (* 2 32)))) "the ceiling is drawn: rock in the top left of the level, under the bar")))

(deftest running-scrolls-the-cave
  (let [m (in-the-cave)]
    (harness/hold! m :right)
    (harness/frames! m 90)
    (is (> (cave-x m) 100) "running")
    (is (on-ground? m))
    (is (= :right (facing m)))
    (harness/frames! m 60)
    (is (pos? (camera m)) "the camera follows")
    (is (= 120 (- (cave-x m) (camera m))) "keeping the player in the middle of the screen")
    (is (= (- (cave-x m) (camera m)) (first (harness/where m :player))) "and that's where they're drawn")
    (harness/hold! m :left)
    (harness/frames! m 20)
    (is (= :left (facing m)))))

(deftest the-walls-stop-the-player
  (let [m (in-the-cave)]
    (harness/hold! m :left)
    (harness/frames! m 80)
    (is (<= 12 (cave-x m) 16) "the rock on the left (a block wide) stops them")))

(deftest a-jump-goes-up-and-lands
  (let [m (in-the-cave)
        floor (cave-y m)]
    (harness/hold! m :a)
    (harness/frame! m)
    (harness/hold! m :a)
    (harness/frames! m 10)
    (is (< (cave-y m) floor) "off the ground")
    (is (not (on-ground? m)))
    (harness/hold! m)
    (harness/frames! m 80)
    (is (= floor (cave-y m)) "and back on it")
    (is (on-ground? m))))

(deftest a-ledge-can-be-jumped-up-onto
  (let [m (in-the-cave)]
    ;; under the ledge in row 10 (columns 9 to 12): jump straight up
    (put-in-cave! m (* 16 10) 176)
    (harness/frames! m 3)
    (harness/hold! m :a)
    (harness/frames! m 40)
    (harness/hold! m)
    (harness/frames! m 40)
    (is (< (cave-y m) 176) "standing on the ledge, higher than the floor")
    (is (on-ground? m))))

(deftest a-pit-costs-a-heart
  (let [m (in-the-cave)
        before (hearts m)]
    (put-in-cave! m (* 16 23) 176)                      ; over the pit in columns 22 to 24
    (harness/frames! m 60)
    (is (= (dec before) (hearts m)))
    (is (= :cave (harness/state m)))
    (is (= (:x cave/start) (cave-x m)) "the cave starts again")))

(deftest the-last-heart-ends-the-game-in-a-pit
  (let [m (in-the-cave)]
    (harness/poke-at! m :hearts 1)
    (put-in-cave! m (* 16 23) 176)
    (harness/frames! m 60)
    (is (= :title (harness/state m)))))

(deftest the-door-at-the-end-leads-out
  (let [m (in-the-cave)]
    (put-in-cave! m (- (* 16 60) 4) 176)
    (harness/frames! m 4)
    (is (= :screen (harness/state m)))
    (is (= (:screen world/cave-mouth) (screen m)))
    (is (= [(:x world/cave-mouth) (:y world/cave-mouth)] (harness/where m :player)))
    (is (= (:facing world/cave-mouth) (facing m)))))

(defn- things-of [m type-number]
  (for [i (range 24)
        :when (= type-number (harness/peek-at m (+ (harness/address-of m :thing/type) i)))]
    {:slot i
     :x (+ (harness/peek-at m (+ (harness/address-of m :thing/x) i)) (* 256 (harness/peek-at m (+ (harness/address-of m :thing/x-hi) i))))
     :y (harness/peek-at m (+ (harness/address-of m :thing/y) i))}))
(defn- coins [m] (things-of m 1))
(defn- beetles [m] (things-of m 2))
(defn- coin-count [m] (+ (* 10 (harness/peek-at m :coin-digits)) (harness/peek-at m (inc (harness/address-of m :coin-digits)))))

(deftest the-cave-has-its-coins-and-beetles
  (let [m (in-the-cave-with-things)
        placed (group-by first cave/things)]
    (is (= (count (placed :coin)) (count (coins m))))
    (is (= (count (placed :beetle)) (count (beetles m))))
    (is (every? true? (map (fn [[_ px py] {:keys [x y]}] (and (<= (abs (- x px)) 40) (= y py)))
                           (sort-by second (placed :beetle))
                           (sort-by :x (beetles m))))
        "each beetle is where the level puts it (give or take the steps it's taken)")
    (is (zero? (coin-count m)))))

(deftest touching-a-coin-picks-it-up
  (let [m (in-the-cave-with-things)
        [coin] (coins m)
        n (count (coins m))]
    (put-in-cave! m (:x coin) (:y coin))
    (harness/frames! m 2)
    (is (= (dec n) (count (coins m))) "the coin is gone")
    (is (= 1 (coin-count m)) "and counted")
    (testing "and it stays gone when the cave starts again"
      (put-in-cave! m 40 200)                    ; (below the floor: as if fallen into a pit)
      (harness/frames! m 4)                      ; and the cave starts again
      (is (= (dec n) (count (coins m))))
      (is (= 1 (coin-count m)) "(the player keeps what they have)"))))

(deftest coins-are-counted-in-tens
  (let [m (in-the-cave-with-things)]
    (harness/poke-at! m :coin-digits 0 9)
    (let [[coin] (coins m)]
      (put-in-cave! m (:x coin) (:y coin))
      (harness/frames! m 2))
    (is (= 10 (coin-count m)))))

(deftest a-beetle-walks-to-and-fro-without-falling-off
  (let [m (in-the-cave-with-things)
        [beetle] (sort-by :x (beetles m))
        xs (atom [(:x beetle)])]
    (put-in-cave! m 40 176)
    (harness/poke-at! m :invincible 0)
    (dotimes [_ 900]
      (harness/poke-at! m :hearts 3)
      (harness/frame! m)
      (let [b (first (filter #(= (:slot beetle) (:slot %)) (beetles m)))]
        (when b (swap! xs conj (:x b)))))
    (is (< (apply min @xs) (apply max @xs)) "it moves")
    (is (every? #(<= 16 % 352) @xs) "and turns round at the ends of its floor, not falling off it")))

(deftest a-beetle-hurts-the-player
  (let [m (in-the-cave-with-things)
        [beetle] (sort-by :x (beetles m))
        before (hearts m)]
    (put-in-cave! m (:x beetle) 176)
    (harness/frames! m 3)
    (is (= (dec before) (hearts m)))
    (is (= (inc (count (filter #(not= (:slot beetle) (:slot %)) (beetles m)))) (count (beetles m))) "(the beetle's still there)")
    (testing "and then they flicker, when nothing hurts them"
      (harness/frames! m 10)
      (is (= (dec before) (hearts m))))))

(deftest jumping-on-a-beetle-squashes-it
  (let [m (in-the-cave-with-things)
        [beetle] (sort-by :x (beetles m))
        before (hearts m)
        n (count (beetles m))]
    (put-in-cave! m (:x beetle) 140)                  ; above it
    (loop [i 0]
      (when (and (< i 40) (= n (count (beetles m))))
        (harness/frame! m)
        (recur (inc i))))
    (is (= (dec n) (count (beetles m))) "the beetle's gone")
    (is (= before (hearts m)) "and the player's fine")
    (is (not (on-ground? m)) "bouncing")))

(deftest the-coin-counter-is-drawn
  (let [m (in-the-cave-with-things)
        coin-icon (tileset/tile art/sprite-tiles :coin-icon)
        tiles (set (for [i (range 64)] (harness/peek-at m (+ 0x200 (* 4 i) 1))))]
    (is (contains? tiles coin-icon))))

;; ---------------------------------------------------------------------------
;; The cave's feel: Super Mario Bros.' numbers (cartridj.platformer/smb1)

(defn- cave-vx
  "The player's sideways speed in the cave, pixels a frame."
  [m]
  (let [hi (harness/peek-at m (inc (harness/address-of m :cave/vx)))]
    (+ (if (> hi 127) (- hi 256) hi) (/ (harness/peek-at m :cave/vx) 256))))

(defn- frames-until
  "How many frames (up to `limit`) of holding `buttons` until `done?`."
  [m buttons done? limit]
  (apply harness/hold! m buttons)
  (loop [n 0]
    (if (or (done? m) (>= n limit))
      n
      (do (harness/frame! m) (recur (inc n))))))

(defn- near? [expected actual tolerance] (<= (- expected tolerance) actual (+ expected tolerance)))

(deftest walking-speeds-up-to-a-top-speed
  (let [m (in-the-cave)
        n (frames-until m [:right] #(>= (cave-vx %) 1.49) 100)]
    (is (<= 38 n 48) "about 43 frames to walking speed: it speeds up slowly")
    (harness/frames! m 30)
    (is (near? 1.5 (cave-vx m) 0.01) "and walking tops out at 1.5 pixels a frame")))

(deftest running-is-faster-with-b
  (let [m (in-the-cave)]
    (put-in-cave! m 40 176)
    (harness/hold! m :right :b)
    (harness/frames! m 110)
    (is (near? 2.5 (cave-vx m) 0.01) "running tops out at 2.5")
    (testing "and letting go of B slows it back down to walking speed"
      (harness/hold! m :right)
      (harness/frames! m 40)
      (is (near? 1.5 (cave-vx m) 0.01)))))

(deftest letting-go-slows-the-player-down
  (let [m (in-the-cave)]
    (put-in-cave! m 40 176)
    (frames-until m [:right] #(>= (cave-vx %) 1.49) 100)
    (let [n (frames-until m [] #(zero? (cave-vx %)) 100)]
      (is (<= 25 n 35) "friction takes about half a second to stop from walking speed"))))

(deftest turning-round-skids
  (let [m (in-the-cave)]
    (put-in-cave! m 40 176)
    (harness/hold! m :right :b)
    (harness/frames! m 100)
    (let [n (frames-until m [:left] #(<= (cave-vx %) 0) 100)
          m2 (in-the-cave)
          _ (put-in-cave! m2 40 176)
          _ (harness/hold! m2 :right :b)
          _ (harness/frames! m2 100)
          slow (frames-until m2 [] #(<= (cave-vx %) 0) 100)]
      (is (<= 20 n 30) "pushing the other way stops a run in about 25 frames")
      (is (< n slow) "quicker than just letting go"))))

(defn- apex
  "How high (pixels) the player goes in a jump, holding `buttons` all the way up
  (A for `hold` frames). Starts from the floor, at the start of the level."
  [m buttons hold]
  (let [floor (cave-y m)]
    (harness/hold! m)
    (loop [n 0 best floor]
      (if (>= n 120)
        (- floor best)
        (do (if (< n hold) (apply harness/hold! m buttons) (apply harness/hold! m (remove #{:a} buttons)))
            (harness/frame! m)
            (recur (inc n) (min best (cave-y m))))))))

(deftest a-standing-jump-is-about-four-blocks
  (let [m (in-the-cave)]
    (is (<= 62 (apex m [:a] 120) 74))))

(deftest holding-a-longer-goes-higher
  (let [tap (apex (in-the-cave) [:a] 1)
        hold (apex (in-the-cave) [:a] 120)]
    (is (< tap 40) "a tap is a hop")
    (is (< (* 1.8 tap) hold) "and holding it is a leap")))

(deftest a-running-jump-is-higher-and-longer
  (let [m (in-the-cave)
        _ (put-in-cave! m 40 176)
        _ (harness/hold! m :right :b)
        _ (harness/frames! m 100)
        floor (cave-y m)
        x0 (cave-x m)
        best (atom floor)]
    (dotimes [i 100]
      (harness/hold! m :right :b :a)
      (harness/frame! m)
      (swap! best min (cave-y m)))
    (is (<= 76 (- floor @best) 92) "about five blocks at a run")))

(deftest in-the-air-the-player-keeps-their-speed
  (let [m (in-the-cave)]
    (put-in-cave! m 40 176)
    (frames-until m [:right] #(>= (cave-vx %) 1.49) 100)
    (harness/hold! m :right :a)
    (harness/frames! m 3)
    (harness/hold! m)
    (let [v (cave-vx m)]
      (harness/frames! m 12)
      (is (not (on-ground? m)))
      (is (= v (cave-vx m)) "no friction while nothing's held and they're in the air"))))

(deftest a-jump-from-a-walk-cant-be-steered-up-to-a-run
  (let [m (in-the-cave)]
    (put-in-cave! m 40 176)
    (frames-until m [:right] #(>= (cave-vx %) 1.49) 100)
    (harness/hold! m :right :a)
    (harness/frames! m 3)
    (harness/hold! m :right :b :a)           ; B only now, in the air
    (harness/frames! m 20)
    (is (not (on-ground? m)))
    (is (near? 1.5 (cave-vx m) 0.01) "still no faster than walking")))

(deftest the-heavy-gravity-has-a-top-speed
  (let [m (in-the-cave)]
    (put-in-cave! m (* 16 23) 100)           ; above the first pit
    (let [fastest (atom 0)]
      (dotimes [_ 20]
        (harness/frame! m)
        (swap! fastest max (let [hi (harness/peek-at m (inc (harness/address-of m :cave/vy)))] (if (> hi 127) 0 hi))))
      (is (= 4 @fastest) "falling at most 4 pixels a frame"))))

;; ---------------------------------------------------------------------------
;; Sounds

(defn- hush!
  "Forget what's been written to the sound chip's registers."
  [m]
  (doseq [a (range 0x4000 0x4010)] (harness/poke-at! m a 0xEE)))

(defn- playing
  "The effects whose registers are what the game last wrote to their channels."
  [m]
  (set (for [[id {:keys [channel] :as effect}] sounds/effects
             :let [base (hw/registers channel)]
             :when (= (sound/registers effect) (map #(harness/peek-at m (+ base %)) (range 4)))]
         id)))

(defn- heard
  "The sounds that `n` frames of `m` start, one set a frame, the empty ones left out."
  [m n]
  (vec (remove empty? (for [_ (range n)] (do (hush! m) (harness/frame! m) (playing m))))))

(deftest every-sound-is-different
  (is (apply distinct? (map (juxt :channel sound/registers) (vals sounds/effects)))))

(deftest fighting-sounds
  (let [m (in-the-park! 4 :right)]
    (hush! m)
    (harness/press! m :b)
    (is (= #{:hit} (playing m)) "a hit cuts off the swish")
    (is (= [] (heard m 24)) "once, not every frame")
    (harness/press! m :b) (harness/frames! m 24)
    (hush! m)
    (harness/press! m :b)
    (is (= #{:boom} (playing m)) "the last one")
    (harness/frames! m 60)
    (walk! m :left 30)
    (hush! m)
    (harness/press! m :b)
    (is (= #{:swing} (playing m)) "nobody there")
    (harness/frames! m 24)
    (harness/poke-at! m :items (bit-or (harness/peek-at m :items) (menu/item-bit :sword)))
    (hush! m)
    (harness/press! m :b)
    (is (= #{:slash} (playing m)))))

(deftest getting-hurt-has-a-sound
  (doseq [[hearts expected] [[3 :hurt] [1 :over]]]
    (let [m (in-the-park! 0 :right)]
      (harness/poke-at! m :hearts hearts)
      (harness/poke-at! m :invincible 0)
      (is (= #{expected} (first (heard m 5))) (str hearts " hearts")))))

(deftest words-tick
  (let [m (go-to! (game) house 104 112)]
    (harness/poke-at! m :message (talk/number [:have-one]))
    (harness/poke-at! m :rt/next 3)
    (harness/frames! m 2)
    (is (= :talk (harness/state m)))
    (let [ticks (heard m 40)]
      (is (every? #{#{:letter}} ticks))
      (is (<= 6 (count ticks) 10) "every other letter, a letter every other frame"))
    (harness/hold! m :a) (harness/frame! m) (harness/hold! m)
    (is (= [] (heard m 60)) "but not when hurried along")))

(deftest the-items-screen-ticks
  (let [m (game)]
    (harness/press! m :start) (harness/frames! m 3)
    (hush! m)
    (is (= #{} (playing m)))
    (harness/press! m :right)
    (is (= #{:cursor} (playing m)))))

;; ---------------------------------------------------------------------------
;; Music

(def tunes {:town [[:c4 20] [:e4 20] [:rest 10]], :cave [[:a3 30]]})

(defn- triangle
  "The note the triangle channel was last given, or :rest."
  [m]
  (let [[count-byte _ low high] (map #(harness/peek-at m (+ 0x4008 %)) (range 4))]
    (if (= 0x80 count-byte)
      :rest
      (some #(when (= (sound/triangle-period (sound/note-hz %)) (bit-or low (bit-shift-left (bit-and high 7) 8))) %)
            [:c4 :e4 :a3]))))

(deftest each-place-has-its-tune
  (let [m (harness/boot! (harness/console (poco/build :songs tunes)))]
    (harness/frames! m 5)
    (is (= :rest (triangle m)) "no tune for the title")
    (start! m)
    (is (= :c4 (triangle m)))
    (testing "the next note, and round again"
      (is (= [:c4 :e4 :rest :c4] (map first (partition-by identity (repeatedly 50 #(do (harness/frame! m) (triangle m))))))))
    (testing "it carries on through the items screen, and into the next screen"
      (let [at #(harness/peek-at m :music/at)]
        (loop [n 0] (when (and (not= :e4 (triangle m)) (< n 60)) (harness/frame! m) (recur (inc n))))
        (let [before (at)]
          (harness/press! m :start)
          (is (= :items (harness/state m)))
          (harness/press! m :start) (harness/frames! m 2)
          (is (= :screen (harness/state m)))
          (is (= [before :e4] [(at) (triangle m)]) "the same note, not the start of the tune"))))
    (testing "the cave has its own"
      (harness/poke-at! m :rt/next 4)
      (harness/frames! m 3)
      (is (= :cave (harness/state m)))
      (is (= :a3 (triangle m))))
    (testing "and back at the title, quiet"
      (harness/poke-at! m :rt/next 0)
      (harness/frames! m 3)
      (is (= :rest (triangle m))))))

