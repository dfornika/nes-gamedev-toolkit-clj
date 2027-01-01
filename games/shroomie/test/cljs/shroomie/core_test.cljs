(ns shroomie.core-test
  "Plays Shroomie on NES.cljs's whole console (cartridj.frames), since what's new
  in it, the sky that scrolls by itself, is done by the cartridge and the
  PPU between them: what counts is the picture."
  (:require [cljs.test :refer [deftest is testing]]
            [nes.machine :as machine]
            [cartridj.frames :as frames]
            [cartridj.runtime :as rt]
            [cartridj.screen :as screen]
            [shroomie.core :as shroomie]
            [shroomie.art :as art]
            [shroomie.forest :as forest]
            [shroomie.mushroom :as mushroom]
            [shroomie.pictures :as pictures]
            [shroomie.things :as things]))

(def built (shroomie/build))

(defn- addr [name] (or (get (:symbols built) name) (throw (ex-info (str "No variable " name) {}))))
(defn- peek-at [m name & [i]] (aget ^js (:ram m) (+ (addr name) (or i 0))))
(defn- poke! [m name & bytes]
  (doseq [[i b] (map-indexed vector bytes)] (aset ^js (:ram m) (+ (addr name) i) b)))
(defn- word [m name & [i]] (+ (peek-at m name i) (* 256 (peek-at m name (inc (or i 0))))))
(defn- x-of [m] (word m :player/x 1))
(defn- y-of [m] (peek-at m :player/y 1))
(defn- state [m] (get {0 :title 1 :playing 2 :won} (peek-at m :rt/state)))
(defn- found [m] (+ (* 10 (peek-at m :found)) (peek-at m :found 1)))
(defn- pose [m] (peek-at m :player/pose))

(defn- put! [m x y]
  (poke! m :player/x 0 (bit-and x 0xFF) (bit-shift-right x 8))
  (poke! m :player/y 0 y)
  (poke! m :player/vx 0 0)
  (poke! m :player/vy 0 0)
  (poke! m :player/on-ground 0))

(defn- thing-at [m slot] [(+ (peek-at m :thing/x slot) (* 256 (peek-at m :thing/x-hi slot))) (peek-at m :thing/y slot)])

(defn- over!
  "Keep him above the thing in this slot, as a player would steer."
  [m slot]
  (let [[x _] (thing-at m slot)]
    (poke! m :player/x 0 (bit-and x 0xFF) (bit-shift-right x 8))))

(defn- playing []
  (let [m (frames/machine (:rom built))]
    (frames/run! m [[20 #{}] [2 #{:start}] [30 #{}]])
    m))

(defn- things-of
  "The slots that have a thing of this type in them."
  [m type]
  (filter #(= (get-in things/pool [:types type]) (peek-at m :thing/type %)) (range (:size things/pool))))

(defn- no-foes! [m]
  (doseq [type [:beetle :bee], slot (things-of m type)] (aset ^js (:ram m) (+ (addr :thing/type) slot) 0))
  m)

(defn- mode [m who] (mushroom/modes (peek-at m (keyword (name who) "mode"))))

(defn- go!
  "`n` frames with these buttons on controllers 1 and 2, calling `f` after each."
  ([m n one two] (go! m n one two nil))
  ([m n one two f]
   (dotimes [_ n]
     (frames/hold! m one)
     (doseq [b frames/buttons] (machine/button! m 2 b (contains? two b)))
     (frames/frame! m)
     (when f (f)))
   m))

(defn- both
  "Two players, just begun."
  []
  (let [m (frames/machine (:rom built))]
    (go! m 20 #{} #{}) (go! m 2 #{} #{:start}) (go! m 5 #{} #{})
    (go! m 2 #{:start} #{}) (go! m 30 #{} #{})))

(defn- partner-at [m] [(word m :partner/x 1) (peek-at m :partner/y 1)])

(defn- put-partner! [m x y]
  (poke! m :partner/x 0 (bit-and x 0xFF) (bit-shift-right x 8))
  (poke! m :partner/y 0 y) (poke! m :partner/vx 0 0) (poke! m :partner/vy 0 0))

(deftest the-cartridge
  (is (= 4 (bit-shift-right (nth (:rom built) 6) 4)) "an MMC3")
  (is (<= (count forest/tiles) 256))
  (is (= 64 (:columns forest/level))))

(deftest starting
  (let [m (frames/machine (:rom built))]
    (frames/run! m [[20 #{}]])
    (is (= :title (state m)))
    (frames/run! m [[2 #{:start}] [30 #{}]])
    (is (= :playing (state m)))
    (is (= [(:x forest/start) (:y forest/start)] [(x-of m) (y-of m)]))
    (is (= 14 (count forest/acorns) (peek-at m :acorns-left)))))

(deftest the-sky-scrolls-at-half-speed
  ;; lines of the picture with no sprites on them: the sky and the treetops (40 to 63), the top of
  ;; the forest (64 to 70), and the ground (210 up)
  (let [m (no-foes! (playing))
        line (fn [pic y from n] (vec (for [x (range from (+ from n))] (aget pic (+ x (* 256 y))))))
        first-picture (frames/picture m)
        wrong (atom [])
        steps (atom 0)
        far-moved (atom 0)]
    (is (= 0 (word m :camera/x)))
    (poke! m :player/x 0 140 0)
    (frames/hold! m #{:right})
    (dotimes [_ 90]
      ;; what the NMI is about to show is what the main loop has just worked out
      (let [camera (word m :camera/x)]
        (frames/frame! m)
        (let [pic (frames/picture m)]
          (when (< 0 camera 100)
            (swap! steps inc)
            (swap! far-moved max (quot camera 2))
            (doseq [[y shift] (concat (for [y (range 40 63)] [y (quot camera 2)])
                                      (for [y (range 64 70)] [y camera])
                                      (for [y (range 210 224)] [y camera]))
                    :let [n (- 256 shift)]]
              (when-not (= (line pic y 0 n) (line first-picture y shift n))
                (swap! wrong conj [camera y])))))))
    (is (> @steps 30))
    (is (> @far-moved 20))
    (is (= [] (vec (take 5 @wrong))) "[camera line] where the picture isn't what it should be")))

(deftest jumping-is-squishy
  (let [m (no-foes! (playing))
        {:keys [stand crouch spring rise float fall splat rebound settle]} mushroom/pose
        seen (atom []) top (atom 255)]
    (put! m 24 176)
    (frames/run! m [[40 #{}]])
    (is (<= stand (pose m) (+ 3 stand)))
    (frames/run! m [[3 #{:down}]])
    (is (= crouch (pose m)))
    (frames/run! m [[2 #{}]])
    (frames/run! m [[26 #{:a}] [74 #{}]] (fn [_] (swap! seen conj (pose m)) (swap! top min (y-of m))))
    (is (= [spring rise float fall splat rebound settle]
           (remove #(< % 4) (dedupe @seen))) "stretched, round at the top, then flat")
    (is (<= 48 (- 176 @top) 60) "a full jump clears three blocks")
    (is (= 176 (y-of m)))
    (testing "and letting go early makes it lower"
      (reset! top 255)
      (frames/run! m [[3 #{:a}] [60 #{}]] (fn [_] (swap! top min (y-of m))))
      (is (< 8 (- 176 @top) 40)))))

(defn- gliding? [m who] (pos? (peek-at m (keyword (name who) "gliding"))))

(deftest his-cap-is-a-parachute
  (let [m (no-foes! (playing))
        glide (:glide mushroom/pose)
        ;; how many frames it takes to come down after a full jump
        fall (fn [buttons] (put! m 24 176) (frames/run! m [[20 #{}] [26 #{:a}]])
               (loop [n 0 ys [(y-of m)] poses #{}]
                 (if (or (pos? (peek-at m :player/on-ground)) (> n 200))
                   {:frames n :ys ys :poses poses}
                   (do (frames/run! m [[1 buttons]])
                       (recur (inc n) (conj ys (y-of m)) (conj poses (pose m)))))))
        dropped (fall #{}) floated (fall #{:a})]
    (is (> (:frames floated) (* 1.7 (:frames dropped))) (str (:frames dropped) " frames down, or floating " (:frames floated)))
    (is (every? #(<= 0 % 1) (drop 8 (map - (rest (:ys floated)) (:ys floated)))) "a pixel a frame, no jerking")
    (is (every? (:poses floated) (range glide (+ 4 glide))) "he swings")
    (is (not-any? (:poses dropped) (range glide (+ 4 glide))))
    (testing "he lands softly, and holding on doesn't make him jump again"
      (let [seen (atom #{})]
        (frames/run! m [[20 #{:a}]] (fn [_] (swap! seen conj (pose m))))
        (is (= 176 (y-of m)))
        (is (not (gliding? m :player)))
        (is (not (@seen (:splat mushroom/pose))))
        (is (@seen (:rebound mushroom/pose)))))
    (testing "letting go closes it, and pressing again opens it, however fast he's falling"
      (put! m 24 40)
      (frames/run! m [[15 #{}]])
      (is (not (gliding? m :player)))
      (let [y (y-of m)]
        (frames/run! m [[20 #{:a}]])
        (is (gliding? m :player))
        (is (<= 19 (- (y-of m) y) 21)))
      (let [y (y-of m)]
        (frames/run! m [[12 #{}]])
        (is (not (gliding? m :player)))
        (is (> (- (y-of m) y) 18))))
    (testing "not on the way up"
      (put! m 24 176)
      (frames/run! m [[20 #{}] [20 #{:a}]] (fn [_] (is (not (gliding? m :player))))))))

(deftest two-parachutes
  (let [m (no-foes! (playing))]
    (go! m 2 #{} #{:start}) (go! m 200 #{} #{})
    (is (= [:playing :playing] [(mode m :player) (mode m :partner)]))
    (go! m 26 #{:a} #{:a})
    (go! m 20 #{} #{:a})
    (is (= [false true] [(gliding? m :player) (gliding? m :partner)]) "each has a cap of his own")
    (is (zero? (peek-at m :partner/thrown)) "and doesn't bounce off one who's falling away from him")
    (testing "but gliding down onto one who's standing there does bounce"
      (go! m 100 #{} #{})
      (go! m 2 #{} #{:a}) (go! m 24 #{} #{:a})
      (let [thrown (atom false)]
        (go! m 70 #{} #{:a} #(when (pos? (peek-at m :partner/thrown)) (reset! thrown true)))
        (is @thrown)))))

(defn- cap-of [m who] (mushroom/caps (peek-at m (keyword (name who) "cap"))))

(defn- cap-at [m] (let [a (addr :player/cap-x) ram (:ram m)] [(+ (aget ram (+ 1 a)) (* 256 (aget ram (+ 2 a)))) (peek-at m :player/cap-y)]))

(defn- throw!
  "Press B, and then `buttons` until his cap's back, calling `f` each frame. How many frames that took, or nil."
  ([m buttons] (throw! m buttons (fn [])))
  ([m buttons f]
   (go! m 2 (conj buttons :b) #{} f)
   (loop [n 2]
     (cond (and (> n 20) (= :on (cap-of m :player))) n
           (> n 400) nil
           :else (do (go! m 1 buttons #{} f) (recur (inc n)))))))

(deftest his-cap-is-a-boomerang
  (doseq [[facing sign] [[:right 1] [:left -1]]]
    (testing (name facing)
      (let [m (no-foes! (playing)), path (atom []), poses (atom [])]
        (put! m 120 176) (go! m 20 #{} #{}) (go! m 2 #{facing} #{}) (go! m 20 #{} #{})
        (let [from (x-of m)
              time (throw! m #{} #(do (swap! poses conj (pose m))
                                      (when (not= :on (cap-of m :player)) (swap! path conj (* sign (- (first (cap-at m)) from))))))
              steps (map - (rest @path) @path)
              far (apply max @path)
              [out back] (split-with #(< % far) @path)]
          (is (< 60 time 120) "there and back")
          (is (<= 55 far 75) "about four blocks")
          (is (>= (first steps) 4) "fast")
          (is (every? #(<= -1 % 1) (take 8 (drop (- (count out) 4) steps))) "slow at the far end")
          (is (<= (apply min steps) -3) "and fast again")
          (is (= from (x-of m)) "he hasn't moved")
          (is (= [(:wind-up mushroom/pose) (:whip mushroom/pose)]
                 (filter (set (vals (select-keys mushroom/pose [:wind-up :whip]))) (dedupe @poses))))
          (is (some #(<= 20 % 35) @poses) "bareheaded")
          (is (< (pose m) 4) "and it's on again"))))))

(deftest it-always-comes-back
  (testing "however he moves"
    (doseq [buttons [#{:right} #{:left} #{:down}]]
      (let [m (no-foes! (playing))]
        (put! m 120 176) (go! m 20 #{} #{})
        (let [x (x-of m)]
          (is (some? (throw! m buttons)) (str buttons))
          (when-not (buttons :down) (is (< 30 (abs (- (x-of m) x))) "he can walk while it's away"))))))
  (testing "jumping, with A held: he can't glide without it, and can again after"
    (let [m (no-foes! (playing))]
      (put! m 120 176) (go! m 20 #{} #{}) (go! m 1 #{:a} #{})
      (is (some? (throw! m #{:a} #(when (not= :on (cap-of m :player)) (is (not (gliding? m :player)))))))
      (go! m 40 #{} #{}) (go! m 50 #{:a} #{})
      (is (gliding? m :player))))
  (testing "from both ends of the map"
    (doseq [[x button] [[6 :left] [(- forest/level-width 24) :right]]]
      (let [m (no-foes! (playing))]
        (go! m 2 #{button} #{})
        (put! m x 120)
        (dotimes [i 200] (poke! m :player/vy 0 0) (go! m 1 #{} #{}))    ; (the camera gets there)
        (put! m x 120)
        (is (some? (throw! m #{} #(is (<= 0 (first (cap-at m)) (- forest/level-width 16))))) (str x)))))
  (testing "one cap, one throw: pressing B again does nothing until it's back"
    (let [m (no-foes! (playing))]
      (put! m 120 176) (go! m 20 #{} #{}) (go! m 2 #{:b} #{}) (go! m 25 #{} #{})
      (let [[x _] (cap-at m)]
        (go! m 2 #{:b} #{}) (go! m 8 #{} #{})
        (is (zero? (peek-at m :player/throwing)))
        (is (> (first (cap-at m)) (dec x))))))
  (testing "and if he's hurt, he has it when he's back"
    (let [m (no-foes! (playing))]
      (put! m 120 176) (go! m 20 #{} #{}) (go! m 2 #{:b} #{}) (go! m 15 #{} #{})
      (is (= :out (cap-of m :player)))
      (put! m (+ 4 (* 21 16)) 190) (go! m 130 #{} #{})
      (is (= [:playing :on] [(mode m :player) (cap-of m :player)])))))

(deftest a-wall-turns-it-round
  (let [wall (first (for [y (range 4 12) x (range 1 60)
                          :let [solid? #(= :solid (:kind (forest/metatiles (forest/legend (get-in art/rows [%1 %2])))))]
                          :when (and (solid? y x) (solid? (inc y) (dec x)) (not-any? #(solid? y %) (range (max 0 (- x 4)) x)))] [x y]))]
    (is (some? wall) "the map has one")
    (let [[bx by] wall, m (no-foes! (playing)), furthest (atom 0)]
      (put! m (- (* 16 bx) 40) (* 16 by)) (go! m 150 #{} #{})
      (is (some? (throw! m #{} #(when (= :out (cap-of m :player)) (swap! furthest max (first (cap-at m)))))))
      (is (<= (- (* 16 bx) 16) @furthest (+ 2 (* 16 bx)))))))

(deftest hitting-things-with-it
  (doseq [type [:beetle :bee]]
    (let [m (playing) slot (first (things-of m type)), hit (atom false)]
      (poke! m :player/safe 200)
      ;; (in the air beside it, held there)
      (throw! m #{} #(let [[x y] (thing-at m slot)]
                       (when (= :on (cap-of m :player)) (put! m (- x 40) y))
                       (when (pos? (peek-at m :thing/timer slot)) (reset! hit true))))
      (is @hit (str type))
      (is (empty? (filter #{slot} (things-of m type))))))
  (testing "it fetches acorns"
    (let [m (no-foes! (playing))
          ;; the first along the ground, by itself
          [_ x y] (apply min-key second (filter #(= 176 (nth % 2)) forest/acorns))]
      (put! m (- x 40) y) (go! m 10 #{} #{})
      (is (= 0 (found m)))
      (throw! m #{})
      (is (= 1 (found m))))))

(deftest the-ends-of-the-map
  (let [m (no-foes! (playing))]
    (frames/run! m [[60 #{:left}]])
    (is (<= 0 (x-of m) 4))
    (put! m 980 170)
    (frames/run! m [[350 #{:right}]])           ; (the camera catches up, 3 pixels a frame)
    (is (<= (- forest/level-width 20) (x-of m) (- forest/level-width 16)))
    (is (= (- forest/level-width 256) (word m :camera/x)))))

(deftest a-pit
  (let [m (playing)]
    (put! m 48 176)                              ; on the first acorn
    (frames/run! m [[3 #{}]])
    (is (= 1 (found m)))
    (put! m (+ 4 (* 21 16)) 190)
    (frames/run! m [[130 #{}]])
    (is (= :playing (state m)))
    (is (= [(:x forest/start) (:y forest/start)] [(x-of m) (y-of m)]) "back to the start")
    (is (= [1 13] [(found m) (peek-at m :acorns-left)]) "with the acorn he had")))

(deftest every-acorn
  (let [m (no-foes! (playing))]
    (doseq [[i [_ x y]] (map-indexed vector forest/acorns)]
      (put! m x y)
      (frames/run! m [[1 #{}]])
      (is (= (inc i) (found m))))
    (frames/run! m [[20 #{}]])
    (is (= :won (state m)))
    (frames/run! m [[2 #{:start}] [20 #{}]])
    (is (= :title (state m)) "and then there's the choice again")
    (frames/run! m [[2 #{:start}] [20 #{}]])
    (is (= [:playing 0 14] [(state m) (found m) (peek-at m :acorns-left)]))))

(deftest squashing-enemies
  (doseq [type [:beetle :bee], held [#{} #{:a}]]
    (let [m (playing)
          slot (first (things-of m type))
          [x y] (thing-at m slot)
          landed (atom nil)]
      (put! m x (- y 40))
      (go! m 90 held #{} #(when (nil? @landed)        ; (with A held he floats down, and they don't wait)
                              (if (pos? (peek-at m :thing/timer slot)) (reset! landed (y-of m)) (over! m slot))))
      (is (some? @landed) (str type " is squashed"))
      (is (= :playing (mode m :player)))
      (is (empty? (filter #{slot} (things-of m type))) "and then gone")))
  (testing "holding A throws him higher"
    (let [height (fn [held]
                   (let [m (playing), slot (first (things-of m :beetle)), [x y] (thing-at m slot), top (atom 255), down (atom false)]
                     (put! m x (- y 20))
                     (go! m 60 held #{} #(do (when (pos? (peek-at m :thing/timer slot)) (reset! down true))
                                             (when @down (swap! top min (y-of m)))))
                     (- y @top)))]
      (is (> (height #{:a}) (+ 15 (height #{})) 20)))))

(deftest being-hurt
  (let [m (playing)
        foes #(count (mapcat (partial things-of m) [:beetle :bee]))
        slot (first (things-of m :beetle))
        [x y] (thing-at m slot)]
    (put! m 48 176) (go! m 3 #{} #{})
    (put! m (- x 8) y) (poke! m :player/safe 200)
    (go! m 5 #{} #{})
    (is (= :playing (mode m :player)) "not while he's blinking")
    (poke! m :player/safe 0)
    (aset ^js (:ram m) (+ (addr :thing/type) (last (things-of m :bee))) 0)
    (is (= (dec (count forest/foes)) (foes)))
    (go! m 2 #{} #{})
    (is (= :hurt (mode m :player)))
    (go! m 200 #{} #{})
    (is (= [:playing (:x forest/start) (:y forest/start)] [(mode m :player) (x-of m) (y-of m)]) "back to the start")
    (is (= [1 13] [(found m) (peek-at m :acorns-left)]) "with the acorn he had")
    (is (= (count forest/foes) (foes)) "and the enemies are all back")))

(deftest enemies-stay-where-they-belong
  (let [m (playing)
        slots (vec (for [type [:beetle :bee], slot (things-of m type)] [type slot]))
        began (into {} (for [[_ slot] slots] [slot (thing-at m slot)]))
        seen (atom (zipmap (map second slots) (repeat [])))]
    (dotimes [_ 1400]
      (poke! m :player/safe 200)
      (frames/frame! m)
      (doseq [[_ slot] slots] (swap! seen update slot conj (thing-at m slot))))
    (is (= 6 (count slots)))
    (doseq [[type slot] slots
            :let [[x0 y0] (began slot), places (@seen slot), xs (map first places), ys (map second places)]]
      (if (= type :beetle)
        (do (is (= #{y0} (set ys)) "a beetle stays on the ground")
            (is (< 60 (- (apply max xs) (apply min xs))) "and gets about")
            (is (< -1 (apply min xs) (apply max xs) (- forest/level-width 15))))
        (do (is (<= 46 (- (apply max xs) (apply min xs)) 50))
            (is (<= 6 (- (apply max ys) (apply min ys)) 9)))))))

(deftest one-player-or-two
  (doseq [[presses wanted] {[] :absent
                            [:down] :playing
                            [:select] :playing
                            [:down :up] :absent
                            [:down :down :down] :playing}]
    (testing (str "after pressing " presses)
      (let [m (frames/machine (:rom built))
            sprites (fn [] (count (filter #(< (peek-at m :oam (* 4 %)) 240) (range 64))))]
        (go! m 20 #{} #{})
        (doseq [button presses] (go! m 3 #{button} #{}) (go! m 3 #{} #{}))
        (is (= :title (state m)))
        (is (= (if (= wanted :playing) 12 8) (sprites)) "the second mushroom is there if he's playing")
        (is (= (if (= wanted :playing) 123 107) (apply min (map #(peek-at m :oam (* 4 %)) (range 12)))) "the acorn's by the choice")
        (go! m 2 #{:start} #{}) (go! m 30 #{} #{})
        (is (= [:playing :playing wanted] [(state m) (mode m :player) (mode m :partner)]))
        (go! m 120 #{} #{:right :a})
        (is (= [:playing wanted] [(mode m :player) (mode m :partner)]) "a second controller's buttons don't bring him in")))))

(deftest the-second-player
  (testing "isn't there until asked for"
    (let [m (playing)]
      (is (= [:playing :absent] [(mode m :player) (mode m :partner)]))
      (testing "and can join a game that's going on, where the first is"
        (put! m 200 176) (no-foes! m)
        (go! m 2 #{} #{:start}) (go! m 90 #{} #{})
        (is (= :playing (mode m :partner)))
        (is (= [200 176] (partner-at m))))))
  (testing "has a controller of their own"
    (let [m (no-foes! (both))
          [x _] (partner-at m), x1 (x-of m)]
      (is (= [:playing :playing] [(mode m :player) (mode m :partner)]))
      (go! m 40 #{} #{:right})
      (is (= x1 (x-of m)))
      (is (> (first (partner-at m)) (+ x 30)))
      (go! m 10 #{:a} #{})
      (is (< (y-of m) 160))
      (is (= 176 (second (partner-at m))))))
  (testing "shares the acorns"
    (let [m (no-foes! (both))]
      (put-partner! m 48 176) (go! m 2 #{} #{})
      (is (= 1 (found m))))))

(deftest both-stay-on-the-screen
  (let [m (no-foes! (both)) out (atom []) cameras (atom [])
        look #(let [camera (word m :camera/x)]
                (swap! cameras conj camera)
                (doseq [[who x] {:player (x-of m) :partner (first (partner-at m))} :when (= :playing (mode m who))]
                  (when-not (<= -1 (- x camera) 240) (swap! out conj [x camera]))))]
    (go! m 260 #{} #{:right} look)
    (is (< 225 (- (first (partner-at m)) (x-of m)) 240) "one waits, and the other can go no further")
    (go! m 120 #{:right} #{:right} look)
    (go! m 200 #{:right} #{:left} look)
    (is (= [] @out))
    (is (every? #(<= -3 % 3) (map - (rest @cameras) @cameras)))))

(deftest dropping-out-and-coming-back
  (testing "one in a pit comes back beside the other"
    (let [m (no-foes! (both))]
      (put! m 200 176) (put-partner! m (+ 4 (* 21 16)) 190)
      (go! m 30 #{} #{})
      (is (= [:playing :away] [(mode m :player) (mode m :partner)]))
      (go! m 110 #{} #{})
      (is (= [:playing [200 176]] [(mode m :partner) (partner-at m)]))
      (is (= 200 (x-of m)) "who hasn't moved")))
  (testing "both, and it's back to the start"
    (let [m (no-foes! (both))]
      (put! m (+ 4 (* 21 16)) 190) (put-partner! m (+ 4 (* 21 16)) 170)
      (go! m 160 #{} #{})
      (is (= [:playing :playing] [(mode m :player) (mode m :partner)]))
      (is (= [(:x forest/start) (- (:x forest/start) 12)] [(x-of m) (first (partner-at m))])))))

(deftest two-caps
  (let [m (no-foes! (both))]
    (put! m 120 176) (put-partner! m 180 176) (go! m 20 #{} #{})
    (go! m 2 #{} #{:b}) (go! m 15 #{} #{})
    (is (= [:on :out] [(cap-of m :player) (cap-of m :partner)]))
    (go! m 2 #{:b} #{}) (go! m 15 #{} #{})
    (is (= :out (cap-of m :player)))
    (is (not= :on (cap-of m :partner)))
    (go! m 120 #{} #{})
    (is (= [:on :on] [(cap-of m :player) (cap-of m :partner)]) "each gets his own")))

(deftest a-mushroom-is-a-trampoline
  (let [m (no-foes! (both)) top (atom 255) poses (atom #{})]
    (poke! m :player/safe 0)
    (put-partner! m 200 176) (put! m 202 130)
    (go! m 90 #{} #{} #(do (swap! poses conj (peek-at m :partner/pose))
                           (when (neg? (- (y-of m) 130)) (swap! top min (y-of m)))))
    (is (< @top (- 176 16 64)) "higher than his own jump would take him")
    (is (contains? @poses (:splat mushroom/pose)) "and the other's squashed")))

(deftest frames-finish-in-time
  ;; a picture ends as vertical blank begins: the main loop should be done, and waiting
  (let [m (playing) late (atom 0)]
    (frames/run! m [[60 #{:right}] [20 #{:right :a}] [40 #{:right}] [20 #{:left :a}] [40 #{:left}]]
                 (fn [_] (when (zero? (peek-at m :rt/ready)) (swap! late inc))))
    (is (= :playing (state m)))
    (is (= 0 @late)))
  (testing "with two playing, and throwing, all through the forest"
    (let [m (both) late (atom 0) furthest (atom 0)
          ;; (drawing the whole level, after both fall in a pit, takes several frames: the picture's off)
          check #(do (swap! furthest max (x-of m))
                     (when (and (zero? (peek-at m :rt/ready)) (pos? (peek-at m :rt/ctrl))) (swap! late inc)))]
      (dotimes [_ 22]
        (poke! m :player/safe 200) (poke! m :partner/safe 200)
        (go! m 2 #{:right :b} #{:right :b} check)
        (go! m 24 #{:right :a} #{:right} check)
        (go! m 20 #{:right} #{:right :a} check))
      (is (> @furthest 600))
      (is (= 0 @late)))))

(deftest the-sky-has-to-repeat
  (let [rows (update (vec art/rows) 0 #(str (subs % 0 40) "cd" (subs % 42)))
        level (screen/level {:metatiles forest/metatiles :legend forest/legend :rows rows})
        game {:name "x" :initial :a :states [[:a {}]] :variables [[:far {:x :u16}]]
              :tiles forest/tiles :sprite-tiles pictures/sprite-tiles :palettes pictures/palettes
              :mapper :mmc3 :split {:line 64 :x :far/x} :metatiles forest/metatiles :levels {:l level}}]
    (is (thrown-with-msg? js/Error #"repeat every 32 columns: row 0" (rt/program game)))
    (is (thrown-with-msg? js/Error #":split needs an :mmc3" (rt/program (dissoc game :mapper))))))
