(ns shroomie.core-test
  "Plays Shroomie on NES.cljs's whole console (cartridj.frames), since what's new
  in it, the sky that scrolls by itself, is done by the cartridge and the
  PPU between them: what counts is the picture."
  (:require [cljs.test :refer [deftest is testing]]
            [nes.cartridge :as cartridge]
            [nes.machine :as machine]
            [cartridj.frames :as frames]
            [cartridj.runtime :as rt]
            [cartridj.screen :as screen]
            [cartridj.tall :as tall]
            [shroomie.core :as shroomie]
            [shroomie.art :as art]
            [shroomie.forest :as forest]
            [shroomie.mushroom :as mushroom]
            [shroomie.pictures :as pictures]
            [shroomie.raccoon :as raccoon]
            [shroomie.things :as things]
            [shroomie.title :as title]))

(def built (shroomie/build))

(defn- addr [name] (or (get (:symbols built) name) (throw (ex-info (str "No variable " name) {}))))
(defn- peek-at [m name & [i]] (aget ^js (:ram m) (+ (addr name) (or i 0))))
(defn- poke! [m name & bytes]
  (doseq [[i b] (map-indexed vector bytes)] (aset ^js (:ram m) (+ (addr name) i) b)))
(defn- word [m name & [i]] (+ (peek-at m name i) (* 256 (peek-at m name (inc (or i 0))))))
(defn- x-of [m] (word m :player/x 1))
(defn- y-of [m] (peek-at m :player/y 1))
(defn- state [m] (get {0 :title 1 :playing 2 :card 3 :climbing 4 :won} (peek-at m :rt/state)))
(defn- found [m] (+ (* 10 (peek-at m :found)) (peek-at m :found 1)))
(defn- pose [m] (peek-at m :player/pose))

(defn- put! [m x y]
  (poke! m :player/x 0 (bit-and x 0xFF) (bit-shift-right x 8))
  (poke! m :player/y 0 y)
  (poke! m :player/vx 0 0)
  (poke! m :player/vy 0 0)
  (poke! m :player/on-ground 0))

(defn- raccoon-state [s] (second (raccoon/state s)))

(defn- look-at! "The camera's there already." [m x]
  (poke! m :focus/x (bit-and x 0xFF) (bit-shift-right x 8)))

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
  (is (= 128 (:columns forest/level))))

(deftest starting
  (let [m (frames/machine (:rom built))]
    (frames/run! m [[20 #{}]])
    (is (= :title (state m)))
    (frames/run! m [[2 #{:start}] [30 #{}]])
    (is (= :playing (state m)))
    (is (= [(:x forest/start) (:y forest/start)] [(x-of m) (y-of m)]))
    (is (= 24 (count forest/acorns) (count (things-of m :acorn))))))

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
    (let [m (playing) slot (first (things-of m type)), hit (atom false), gone (atom false)]
      (poke! m :player/safe 200)
      ;; (in the air beside it, held there)
      (throw! m #{} #(let [[x y] (thing-at m slot)]
                       (when (= :on (cap-of m :player)) (put! m (- x 40) y))
                       (when (pos? (peek-at m :thing/timer slot)) (reset! hit true))
                       ;; (looked for now: there's a pit under the bee, and if he falls in they're all back)
                       (when (and @hit (zero? (peek-at m :thing/type slot))) (reset! gone true))))
      (is @hit (str type))
      (is @gone (str type))))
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
    (poke! m :boss/state (raccoon-state :gone))
    ;; in the air, over his house (the camera catches up, 3 pixels a frame)
    (put! m 1700 60)
    (look-at! m 1700)
    (go! m 300 #{:right} #{} #(do (poke! m :player/y 0 60) (poke! m :player/vy 0 0)))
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
    (is (= [1 23] [(found m) (count (things-of m :acorn))]) "with the acorn he had")))

(deftest every-acorn
  (let [m (no-foes! (playing))]
    (doseq [[i [_ x y]] (map-indexed vector forest/acorns)]
      (put! m x y)
      (frames/run! m [[1 #{}]])
      (is (= (inc i) (found m))))
    (is (= :playing (state m)) "that isn't the end: he has to get home")))

(defn- at-home!
  "In the tree: at the top, by his own door."
  [m]
  (let [[column row] forest/climb-door]
    (poke! m :climb/reached (dec (count forest/climb-starts)))
    (poke! m :rt/state 0xFF)                       ; (arrive again, at the highest start)
    (go! m 20 #{} #{})
    (loop [n 0]                                     ; the camera goes up as he does
      (when (and (< n 400) (or (pos? (peek-at m :tall/top)) (pos? (peek-at m :tall/fine))))
        (poke! m :player/y 0 90) (poke! m :player/vy 0 0) (poke! m :player/safe 2)
        (go! m 1 #{} #{}) (recur (inc n))))
    (put! m (* 16 column) (* 16 row))
    (go! m 20 #{} #{})))

(deftest home
  (let [m (no-foes! (playing))]
    (poke! m :boss/state (raccoon-state :gone))
    (put! m (- forest/door 40) 176)
    (look-at! m (- forest/door 40))
    (go! m 10 #{} #{})
    (is (= :playing (state m)))
    (go! m 60 #{:right} #{})
    (is (= :card (state m)) "at the door of his house")
    (go! m 170 #{} #{})
    (is (= :climbing (state m)) "but there's more")
    (at-home! m)
    (is (= :won (state m)) "and now he's home")
    (frames/run! m [[2 #{:start}] [20 #{}]])
    (is (= :title (state m)) "and then there's the choice again")
    (frames/run! m [[2 #{:start}] [20 #{}]])
    (is (= [:playing 0 24] [(state m) (found m) (count (things-of m :acorn))]))))

(deftest the-wide-pit-needs-his-cap
  ;; the first pit past column 64: jump at its edge, and hold A or don't
  (let [solid? #(= :solid (:kind (forest/metatiles (forest/legend (get-in art/rows [12 %])))))
        edge (first (remove solid? (range 64 128)))
        far (first (filter solid? (range edge 128)))
        over? (fn [gliding?]
                (let [m (no-foes! (playing))]
                  (put! m (- (* 16 edge) 60) 176)
                  (go! m 30 #{} #{})
                  (while (< (x-of m) (- (* 16 edge) 10)) (go! m 1 #{:right} #{}))
                  (go! m 24 #{:right :a} #{})
                  (go! m 90 (if gliding? #{:right :a} #{:right}) #{})
                  (and (= :playing (mode m :player)) (>= (+ 12 (x-of m)) (* 16 far)))))]
    (is (= 6 (- far edge)))
    (is (over? true))
    (is (not (over? false)))))

;; ---------------------------------------------------------------------------
;; The raccoon

(defn- raccoon [m] (raccoon/states (peek-at m :boss/state)))
(defn- across "Where he is on the screen." [m] (- (x-of m) (word m :camera/x)))

(defn- until!
  "Frames until `ready?` (or 600), with these buttons. Was it?"
  ([m ready?] (until! m #{} ready?))
  ([m held ready?]
   (loop [n 600]
     (cond (ready?) true
           (zero? n) false
           :else (do (go! m 1 held #{}) (recur (dec n)))))))

(defn- at-the-raccoon
  "Arrived in his clearing, and he's just landed."
  ([] (at-the-raccoon (playing)))
  ([m]
   (put! m (- forest/arena-focus 30) 176)
   (look-at! m (- forest/arena-focus 30))
   (until! m #{:right} #(= :landing (raccoon m)))
   (until! m #(= :standing (raccoon m)))
   m))

(defn- stun! [m]
  (poke! m :boss/state (raccoon-state :dizzy))
  (poke! m :boss/timer 100))

(defn- land-on! [m]
  (put! m (+ forest/arena (peek-at m :boss/x 1) 16) 110)
  (until! m #(or (not= 0 (bit-and 0x80 (peek-at m :player/vy 1))) (not= :playing (mode m :player)))))

(deftest he-drops-in
  (let [m (at-the-raccoon)]
    (is (= [forest/arena 1] [(word m :camera/x) (peek-at m :checkpoint)]))
    (is (= [204 (- 192 48)] [(peek-at m :boss/x 1) (peek-at m :boss/y)]) "on the ground"))
  (testing "and they can't get past him, or back"
    (doseq [[button side] [[:left 3] [:right 238]]]
      (let [m (at-the-raccoon)]
        (go! m 250 #{button} #{} #(do (poke! m :player/safe 200) (poke! m :player/y 0 60) (poke! m :player/vy 0 0)))
        (is (= forest/arena (word m :camera/x)))
        (is (<= (- side 3) (across m) (+ side 3)))))))

(deftest he-throws-and-charges
  (let [m (at-the-raccoon), seen (atom [])]
    (go! m 700 #{} #{}
         #(do (poke! m :player/safe 200)
              (when (not= (raccoon m) (peek @seen)) (swap! seen conj (raccoon m)))))
    (let [throw [:standing :winding-up :thrown]]
      (is (= (concat throw throw [:standing :pawing :charging] throw) (take 12 @seen)))))
  (testing "a bad acorn lands where he was"
    (let [m (at-the-raccoon)]
      (go! m 20 #{:left} #{})
      (is (until! m #(= :hurt (mode m :player))))))
  (testing "but not if he's gone on"
    (let [m (at-the-raccoon)]
      (until! m #(= :thrown (raccoon m)))
      (go! m 30 #{:left} #{})
      (until! m #(= [0 0] [(peek-at m :nut-on) (peek-at m :nut-on 1)]))
      (is (= :playing (mode m :player)))))
  (testing "a charge hurts, and goes from one side to the other"
    (let [m (at-the-raccoon)]
      (poke! m :boss/throws 0)
      (until! m #(= :charging (raccoon m)))
      (is (until! m #(= :hurt (mode m :player))))
      (is (until! m #(= :standing (raccoon m))))
      (is (= [4 0] [(peek-at m :boss/x 1) (peek-at m :boss/flip)])))))

(deftest beating-him
  (testing "his cap makes him dizzy, and comes back"
    (let [m (at-the-raccoon)]
      (put! m (+ forest/arena 150) 176) (go! m 5 #{:right} #{}) (go! m 2 #{:b} #{})
      (is (until! m #(= :dizzy (raccoon m))))
      (is (until! m #(zero? (peek-at m :player/cap))))
      (testing "and then touching him does nothing"
        (put! m (+ forest/arena 195) 176) (go! m 20 #{} #{})
        (is (= [:dizzy :playing] [(raccoon m) (mode m :player)])))
      (is (until! m #(not= :dizzy (raccoon m))) "for a while")))
  (testing "a charge isn't stopped by it"
    (let [m (at-the-raccoon)]
      (poke! m :boss/state (raccoon-state :charging)) (poke! m :boss/speed 0 2)
      (put! m (+ forest/arena 120) 176) (go! m 2 #{:b :right} #{}) (go! m 25 #{} #{})
      (is (= :charging (raccoon m)))))
  (testing "landing on him is a bounce, and counts only when he's dizzy"
    (let [m (at-the-raccoon)]
      (land-on! m)
      (is (= [:playing 0 :standing] [(mode m :player) (peek-at m :boss/hits) (raccoon m)]))
      (doseq [n [1 2 3]]
        (stun! m)
        (land-on! m)
        (is (= [n :squashed] [(peek-at m :boss/hits) (raccoon m)])))
      (put! m (+ forest/arena 120) 60)
      (is (until! m #(= :fleeing (raccoon m))))
      (is (until! m #(= :gone (raccoon m))))
      (go! m 100 #{:right} #{})
      (is (< forest/arena (word m :camera/x)) "and the way's clear"))))

(deftest losing-to-him
  (let [m (at-the-raccoon)]
    (stun! m) (land-on! m)
    (put! m (+ forest/arena 120) 230)
    (go! m 120 #{} #{})
    (is (= [:playing :waiting 0] [(mode m :player) (raccoon m) (peek-at m :boss/hits)]))
    (is (= (:x forest/checkpoint) (x-of m)) "near him, not at the start")
    (is (until! m #{:right} #(= :landing (raccoon m))) "and he's there again"))
  (testing "a new game begins at the start"
    (let [m (at-the-raccoon)]
      (poke! m :boss/state (raccoon-state :gone))
      (put! m forest/door 176) (go! m 200 #{} #{})
      (at-home! m)
      (is (= :won (state m)))
      (frames/run! m [[2 #{:start}] [20 #{}] [2 #{:start}] [20 #{}]])
      (is (= [:playing (:x forest/start)] [(state m) (x-of m)])))))

(deftest the-raccoon-with-two
  (testing "if one's hurt the other goes on, and there's time enough in every frame"
    (let [m (both), x (- forest/arena-focus 20), late (atom 0), frame (atom nil)]
      (put! m x 176) (put-partner! m (- x 30) 176)
      (look-at! m x)
      (go! m 60 #{:right} #{:right})
      (is (= :landing (raccoon m)))
      (dotimes [i 420]
        (poke! m :partner/safe 200) (poke! m :player/safe 200)
        (go! m 1 (if (even? (quot i 8)) #{:b} #{:a}) (if (odd? (quot i 8)) #{:b} #{:a})
             #(do (when (= @frame (peek-at m :rt/frame)) (swap! late inc))
                  (reset! frame (peek-at m :rt/frame)))))
      (is (= 0 @late))
      (poke! m :player/safe 0)
      (poke! m :player/mode 2)
      (go! m 100 #{} #{} #(poke! m :partner/safe 200))
      (is (= [:playing :playing] [(mode m :player) (mode m :partner)]))
      (is (not= :waiting (raccoon m)) "the fight goes on"))))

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
    (is (= [1 23] [(found m) (count (things-of m :acorn))]) "with the acorn he had")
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
    (is (= (count forest/foes) 8 (count slots)))
    (doseq [[type slot] slots
            :let [[x0 y0] (began slot), places (@seen slot), xs (map first places), ys (map second places)]]
      (if (= type :beetle)
        (do (is (= #{y0} (set ys)) "a beetle stays on the ground")
            (is (< 60 (- (apply max xs) (apply min xs))) "and gets about")
            (is (< -1 (apply min xs) (apply max xs) (- forest/level-width 15))))
        (do (is (<= 46 (- (apply max xs) (apply min xs)) 50))
            (is (<= 6 (- (apply max ys) (apply min ys)) 9)))))))

;; ---------------------------------------------------------------------------
;; Rolling

(defn- rolling [m who] (mushroom/rolls (peek-at m (keyword (name who) "rolling"))))

(defn- speed [m who] (let [v (word m (keyword (name who) "vx"))] (/ (if (> v 32767) (- v 65536) v) 256)))

(defn- roll!
  "Down and A, for the first player."
  [m]
  (go! m 1 #{:down} #{}) (go! m 1 #{:down :a} #{}))

(def ^:private kind-of-byte (into {} (map (fn [[k n]] [n k])) screen/kinds))

(defn- cartridge-ram [m] (:prg-ram (cartridge/writable (:cart m))))

(defn- block-at [m col row] (kind-of-byte (aget ^js (cartridge-ram m) (+ (* 16 col) row))))

(deftest rolling-along
  (doseq [[facing sign] [[:right 1] [:left -1]]]
    (testing (name facing)
      (let [m (no-foes! (playing)), poses (atom []), xs (atom [])]
        (put! m 130 176) (go! m 20 #{} #{}) (go! m 1 #{facing} #{}) (go! m 20 #{} #{})
        (let [x (x-of m)]
          (roll! m)
          (is (= :rolling (rolling m :player)))
          (go! m 60 #{} #{} #(when (= :rolling (rolling m :player)) (swap! poses conj (pose m)) (swap! xs conj (x-of m))))
          (is (= :no (rolling m :player)))
          (is (< 70 (* sign (- (x-of m) x)) 120) "about five blocks")
          (is (every? #(<= 2 (* sign %) 3) (map - (rest @xs) @xs)))
          (is (= (set (range (:roll mushroom/pose) (+ 4 (:roll mushroom/pose)))) (set @poses)) "round and round")
          (is (= 176 (y-of m)))
          (is (zero? (speed m :player)))))))
  (testing "Down by itself crouches, and A by itself jumps"
    (let [m (no-foes! (playing))]
      (put! m 130 176) (go! m 20 #{} #{}) (go! m 5 #{:down} #{})
      (is (= :no (rolling m :player)))
      (go! m 2 #{} #{}) (go! m 5 #{:a} #{})
      (is (= :no (rolling m :player)))
      (is (< (y-of m) 170))))
  (testing "he keeps his cap on, and needs it"
    (let [m (no-foes! (playing))]
      (put! m 60 176) (go! m 20 #{} #{}) (roll! m) (go! m 2 #{:b} #{}) (go! m 20 #{} #{})
      (is (= [:on 0] [(cap-of m :player) (peek-at m :player/throwing)]))
      (go! m 40 #{} #{}) (go! m 2 #{:b} #{}) (go! m 14 #{} #{})
      (is (= :out (cap-of m :player)))
      (roll! m)
      (is (= :no (rolling m :player)))))
  (testing "off an edge, he falls, still rolling, and doesn't float till A's pressed again"
    (let [m (no-foes! (playing))]
      (put! m 130 176) (go! m 20 #{} #{}) (roll! m)
      (poke! m :player/y 0 60) (go! m 20 #{:down :a} #{})
      (is (= [:rolling false] [(rolling m :player) (gliding? m :player)]))
      (go! m 1 #{} #{}) (go! m 12 #{:a} #{})
      (is (= [:leaping true] [(rolling m :player) (gliding? m :player)])))))

(deftest leaping-out-of-a-roll
  (let [jump (fn [start held]
               (let [m (no-foes! (playing)), top (atom 255)]
                 (put! m 130 176) (go! m 20 #{} #{}) (start m)
                 (let [x (x-of m)]
                   (go! m 1 #{:right} #{}) (go! m 24 #{:right :a} #{} #(swap! top min (y-of m)))
                   (loop [n 0] (when (and (< n 200) (zero? (peek-at m :player/on-ground))) (go! m 1 held #{} #(swap! top min (y-of m))) (recur (inc n))))
                   {:far (- (x-of m) x) :high (- 176 @top) :after (do (go! m 40 #{:right} #{}) [(rolling m :player) (speed m :player)])})))
        run (jump #(go! % 20 #{:right} #{}) #{:right})
        leap (jump #(do (roll! %) (go! % 4 #{} #{})) #{})
        floating (jump #(do (roll! %) (go! % 4 #{} #{})) #{:a})]
    (is (> (:far leap) (* 1.25 (:far run))) (str "further than a running jump " run leap))
    (is (< 20 (:high leap) (- (:high run) 10)) "and lower")
    (is (> (:far floating) (+ 15 (:far leap))) (str "his cap takes him further still " floating))
    (is (= [:no 1.5] (:after leap)) "and then he's only running")))

(deftest rolling-into-things
  (testing "beetles"
    (let [m (playing), slot (first (things-of m :beetle)), [x y] (thing-at m slot), hit (atom false)]
      (look-at! m x) (put! m (- x 50) y) (poke! m :player/on-ground 1) (go! m 3 #{} #{}) (roll! m)
      (go! m 50 #{} #{} #(when (pos? (peek-at m :thing/timer slot)) (reset! hit true)))
      (is @hit)
      (is (= :playing (mode m :player)))
      (is (empty? (filter #{slot} (things-of m :beetle))))))
  (testing "the raccoon: he bounces off, and neither's hurt"
    (let [m (at-the-raccoon)]
      (put! m (+ forest/arena 140) 176) (go! m 3 #{:right} #{}) (roll! m)
      (is (until! m #(= :leaping (rolling m :player))))
      (is (neg? (speed m :player)))
      (go! m 20 #{} #{})
      (is (= [:playing 0] [(mode m :player) (peek-at m :boss/hits)]))))
  (testing "a wall stops him"
    (let [m (no-foes! (playing)), x (* 16 40)]          ; (the end of the tunnel in the hill)
      (look-at! m x) (put! m (- x 40) 176) (go! m 10 #{} #{}) (go! m 1 #{:right} #{}) (roll! m) (go! m 20 #{} #{})
      (is (= :no (rolling m :player)))
      (is (<= (- x 16) (x-of m) (- x 12)))))
  (testing "the edge of the screen too"
    (let [m (no-foes! (playing))]
      (put! m 30 176) (go! m 10 #{} #{}) (go! m 1 #{:left} #{}) (roll! m) (go! m 15 #{} #{})
      (is (= :no (rolling m :player)))
      (is (<= 0 (x-of m) 4))))
  (testing "a pit, and he's not rolling when he's back"
    (let [m (no-foes! (playing))]
      (put! m (+ 4 (* 21 16)) 190) (poke! m :player/rolling 1) (poke! m :player/roll-time 200)
      (go! m 130 #{} #{})
      (is (= [:playing :no] [(mode m :player) (rolling m :player)])))))

(deftest rolling-into-each-other
  (let [m (no-foes! (both)), top (atom 255)]
    (put! m 60 176) (put-partner! m 110 176) (go! m 70 #{} #{})
    (roll! m)
    (go! m 50 #{} #{} #(swap! top min (second (partner-at m))))
    (is (< 20 (- 176 @top) 50) "up he goes")
    (is (> (first (partner-at m)) 190) "and along")
    (is (= [:playing :playing] [(mode m :player) (mode m :partner)]))
    (is (= [:no :no] [(rolling m :player) (rolling m :partner)]))))

(deftest cracked-bricks
  (let [cracked (for [r (range 15) c (range (count (first art/rows))) :when (= \$ (get-in art/rows [r c]))] [c r])
        at-hut (fn [] (let [m (no-foes! (playing))]
                        (look-at! m (* 16 56)) (put! m (* 16 57) 176)
                        ;; (the forest's drawn a column a frame as the camera comes)
                        (go! m 250 #{} #{}) m))]
    (is (= [[34 11] [60 11] [62 11]] cracked))
    (testing "are walls, if you walk"
      (let [m (at-hut)]
        (go! m 60 #{:right} #{})
        (is (= (- (* 16 60) 13) (x-of m)))
        (is (= :solid (block-at m 60 11)))))
    (testing "and a cap bounces off them"
      (let [m (at-hut)] (go! m 2 #{:right} #{}) (throw! m #{}) (is (= [:solid 0] [(block-at m 60 11) (found m)]))))
    (testing "but not if you roll"
      (let [m (at-hut), pictured (fn [] (let [pic (frames/picture m), x0 (- (* 16 60) (word m :camera/x))]
                                          (when (<= 0 x0 240) (vec (for [y (range 177 191) x (range (+ x0 1) (+ x0 15))] (aget pic (+ x (* 256 y))))))))
            late (atom 0), before (pictured)]
        (is (< 1 (count (set before))) "it's drawn")
        (roll! m)
        (go! m 60 #{} #{} #(when (zero? (peek-at m :rt/ready)) (swap! late inc)))
        (is (= [:empty :solid] [(block-at m 60 11) (block-at m 60 10)]) "only the cracked one")
        (is (= 1 (found m)) "there's an acorn in there")
        (is (= 0 @late))
        (go! m 60 #{:left} #{})
        (go! m 30 #{} #{})
        (is (= 1 (count (set (pictured)))) "and it's gone from the picture")
        (testing "until he starts again"
          (put! m (+ 4 (* 69 16)) 190) (go! m 130 #{} #{})
          (is (= :playing (mode m :player)))
          (is (= :solid (block-at m 60 11))))))
    (testing "two of them one after the other, the other way too"
      (let [m (at-hut)]
        (put! m (* 16 64) 176) (go! m 3 #{:left} #{}) (go! m 20 #{} #{})
        (roll! m) (go! m 40 #{} #{}) (roll! m) (go! m 40 #{} #{})
        (is (= [:empty :empty] [(block-at m 60 11) (block-at m 62 11)]))
        (is (= [0 0] [(peek-at m :mend) (peek-at m :mend 1)]) "both drawn")))))

;; ---------------------------------------------------------------------------
;; Up the great tree

(defn- in-tree
  "On the second map, from the `reached`th start, with one playing or two."
  ([] (in-tree 0))
  ([reached] (in-tree reached (playing)))
  ([reached m]
   (poke! m :boss/state (raccoon-state :gone))
   (look-at! m (- forest/door 20))
   (put! m forest/door 176)
   (until! m #(= :climbing (state m)))
   (poke! m :climb/reached reached)
   (poke! m :rt/state 0xFF)
   (go! m 20 #{} #{})
   m))

(defn- height "How far down the map, in pixels, something at `y` in the window is." [m y]
  (+ y (* 16 (peek-at m :tall/top))))

(defn- thing-height [m slot]
  (let [y (+ (peek-at m :thing/y slot) (* 256 (peek-at m :thing/y-hi slot)))]
    (height m (if (> y 32767) (- y 65536) y))))

(defn- carry!
  "Take him up or down, `speed` pixels a frame, till the window's top is `top`."
  ([m speed top] (carry! m speed top (fn [])))
  ([m speed top f]
   (loop [n 0]
     (when (and (not= top (peek-at m :tall/top)) (< n 1500))
       (let [v (bit-and 0xFFFF (* 256 speed))] (poke! m :player/vy (bit-and v 0xFF) (bit-shift-right v 8)))
       (poke! m :player/safe 0)                     ; (the camera's on him, if there's another)
       (go! m 1 #{} #{} f)
       (recur (inc n))))))

(defn- wrong-colors
  "The picture should be the map, drawn from :tall/top and :tall/fine: each color on it comes out as one
  color in the picture. Those that don't. (The third of the screen he's in, and the count's corner, are left out.)"
  [m]
  (let [pic (frames/picture m), top (peek-at m :tall/top), fine (peek-at m :tall/fine)
        names (screen/metatile-order forest/metatiles)
        color (fn [x y]
                (let [row (quot y 16), {:keys [tiles palette]} (forest/metatiles (names (nth (:ids forest/climb) (+ (* 16 row) (quot x 16)))))
                      tile (nth forest/tree-tiles (nth tiles (+ (* 2 (quot (mod y 16) 8)) (quot (mod x 16) 8))))
                      bit #(bit-and 1 (bit-shift-right (nth tile (+ % (mod y 8))) (- 7 (mod x 8))))
                      n (+ (bit 0) (* 2 (bit 8)))]
                  (if (zero? n) :sky (nth pictures/palettes (+ n (* 4 palette))))))
        seen (reduce (fn [acc [x y]]
                       (update acc (color x (+ (* 16 top) fine y)) (fnil conj #{}) (aget pic (+ x (* 256 y)))))
                     {} (for [y (range 30 240 3), x (range 81 256 5)] [x y]))]
    (into {} (filter #(not= 1 (count (val %))) seen))))

(defn- nothing-there! [m] (dotimes [slot (:size things/pool)] (aset ^js (:ram m) (+ (addr :thing/type) slot) 0)))

(deftest the-tree-scrolls
  (let [m (in-tree), steps (atom #{}), wrong (atom []), late (atom 0), last-top (- forest/climb-height 15)
        place #(+ (* 16 (peek-at m :tall/top)) (peek-at m :tall/fine))
        was (atom (place))
        check #(do (swap! steps conj (- (place) @was)) (reset! was (place))
                   (when (zero? (peek-at m :rt/ready)) (swap! late inc)))
        ;; (what's shown is what was worked out the frame before, so look when it's standing still)
        look #(do (poke! m :player/vy 0 0)
                  (dotimes [_ 3] (poke! m :player/vy 0 0) (go! m 1 #{} #{}))
                  (when (seq (wrong-colors m)) (swap! wrong conj [(place) (wrong-colors m)])))]
    (nothing-there! m)
    (go! m 3 #{} #{})
    (is (= last-top (peek-at m :tall/top)))
    (is (= {} (wrong-colors m)))
    (doseq [top [40 36 29 22 14 15 8 3 0]] (carry! m (if (> top (peek-at m :tall/top)) 3 -4) top check) (look) (reset! was (place)))
    (doseq [top [6 13 20 27 28 34 41 last-top]] (carry! m 3.5 top check) (look) (reset! was (place)))
    (is (= [] (take 2 @wrong)) "going up and coming down")
    (is (every? #(<= -5 % 5) @steps))
    (is (= 0 @late))))

(deftest everything-stays-put-as-it-scrolls
  (let [m (no-foes! (in-tree)), acorns (things-of m :acorn)
        where (fn [] (into {} (for [slot acorns] [slot [(first (thing-at m slot)) (thing-height m slot)]])))
        before (where)]
    (is (= (count forest/climb-acorns) (count acorns)))
    (is (= (set (for [[_ c r] forest/climb-acorns] [(* 16 c) (* 16 r)])) (set (vals before))))
    (poke! m :player/x 0 238 0)
    (doseq [[speed top] [[-4 20] [3 30] [-3 0]]]
      (carry! m speed top #(poke! m :player/x 0 238 0))
      (is (= before (where))))))

(deftest a-fall-only-costs-height
  (let [m (no-foes! (in-tree 2))]
    (put! m 238 100)                               ; (past the ends of all the branches)
    (is (until! m #(= (- forest/climb-height 15) (peek-at m :tall/top))) "the camera comes down with him")
    (until! m #(pos? (peek-at m :player/on-ground)))
    (is (= [:climbing :playing (* 16 56)] [(state m) (mode m :player) (height m (y-of m))]))))

(defn- branch "The first and last columns of the branch at `row`, `column`." [row column]
  (let [there? #(#{:one-way :solid} (:kind (forest/metatiles (forest/legend (get-in art/climb-rows [row %] \.)))))]
    [(last (take-while there? (iterate dec column))) (last (take-while there? (iterate inc column)))]))

(defn- hop!
  "As a player would: from where he's standing to the branch at [column row], off the fungus in column `spring` if
  that's given. Is he there?"
  [m [column row] spring]
  (let [standing (fn [] (quot (height m (y-of m)) 16))
        [left right] (branch row column)
        target (* 8 (+ left right))
        here (standing)
        [l r] (branch (inc here) (quot (+ 8 (x-of m)) 16))
        aim (if spring (* 16 spring) target)
        toward (fn [x] (cond (> (- x (x-of m)) 3) #{:right} (< (- x (x-of m)) -3) #{:left} :else #{}))
        ready? #(or (< (abs (- aim (x-of m))) 40)
                    (if (> aim (x-of m)) (> (x-of m) (- (* 16 r) 2)) (< (x-of m) (+ 2 (* 16 l)))))
        thrown (atom false)]
    (loop [n 0] (when (and (< n 200) (not (ready?))) (go! m 1 (toward aim) #{}) (recur (inc n))))
    (go! m 1 (toward aim) #{})
    (loop [n 0]
      (when (pos? (peek-at m :player/thrown)) (reset! thrown true))
      (let [x (if (and spring (not @thrown)) aim target)]
        (when (and (< n 240) (or (< n 4) (zero? (peek-at m :player/on-ground))))
          (go! m 1 (if (and (< n 26) (not @thrown)) (conj (toward x) :a) (toward x)) #{})
          (recur (inc n)))))
    (= (dec row) (standing))))

(deftest it-can-be-climbed
  (let [m (no-foes! (in-tree))]
    (doseq [slot (range (:size things/pool))
            :when (#{(get-in things/pool [:types :beetle]) (get-in things/pool [:types :bee])} (peek-at m :thing/type slot))]
      (aset ^js (:ram m) (+ (addr :thing/type) slot) 0))
    (doseq [[to spring] [[[2 54]] [[7 51]] [[12 48]] [[8 45]] [[3 36] 3] [[9 33]] [[12 24] 13]
                         [[7 21]] [[3 18]] [[6 15]] [[10 12]] [[11 8] 12]]]
      (is (or (hop! m to spring) (hop! m to spring)) (str "to the branch at " to ", from x " (x-of m))))
    (is (= 2 (peek-at m :climb/reached)))
    (go! m 200 #{:left} #{})
    (is (= :won (state m)) "home")
    (is (pos? (found m)))))

(deftest springy-fungus
  (let [m (in-tree), slot (first (sort-by #(- (thing-height m %)) (things-of m :fungus)))
        [x _] (thing-at m slot), top (atom 9999), at (thing-height m slot), sprung (atom false)]
    (no-foes! m)
    (carry! m -2 34)
    (put! m x (- (second (thing-at m slot)) 30))
    (go! m 80 #{} #{} #(do (when (pos? (peek-at m :thing/timer slot)) (reset! sprung true))
                           (when @sprung (swap! top min (height m (y-of m))))))
    (is @sprung)
    (is (< 90 (- at @top) 115) "about six blocks")
    (is (some #{slot} (things-of m :fungus)) "and it's still there")
    (is (= :playing (mode m :player)))))

(deftest starting-again-in-the-tree
  (let [m (no-foes! (in-tree)), [column row] (second forest/climb-starts)
        acorn (first (filter #(= (* 16 53) (thing-height m %)) (things-of m :acorn)))
        [x y] (thing-at m acorn)]
    (put! m x y) (go! m 3 #{} #{})
    (is (= 1 (found m)))
    (carry! m -3 (- row 7))
    (put! m (* 16 column) (- (* 16 (- row (peek-at m :tall/top))) 4))
    (go! m 20 #{} #{})
    (is (= 1 (peek-at m :climb/reached)))
    (let [acorns #(set (for [slot (things-of m :acorn)] [(first (thing-at m slot)) (thing-height m slot)])), before (acorns)]
      (carry! m 3 45)
      (poke! m :player/mode 2) (poke! m :player/vy 0 0)
      (go! m 200 #{} #{})
      (is (= [:climbing :playing] [(state m) (mode m :player)]))
      (is (= [(* 16 column) (* 16 row)] [(x-of m) (height m (y-of m))]) "where he'd got to")
      (is (= before (acorns)) "and the acorns are where they were")
      (is (= (count forest/climb-foes) (count (mapcat (partial things-of m) [:beetle :bee :fungus])))))))

(deftest two-in-the-tree
  (let [m (no-foes! (in-tree 0 (both))), tops (atom []), late (atom 0)
        check #(do (swap! tops conj (+ (* 16 (peek-at m :tall/top)) (peek-at m :tall/fine)))
                   (when (zero? (peek-at m :rt/ready)) (swap! late inc)))]
    (is (= [:playing :playing] [(mode m :player) (mode m :partner)]))
    (put-partner! m 200 176)
    (testing "one goes up, and the other, left behind, drops in beside"
      (let [away (atom false)]
        (carry! m -2 20 #(do (check) (when (= :away (mode m :partner)) (reset! away true))))
        (is @away)
        (dotimes [_ 90] (poke! m :player/vy 0 0) (go! m 1 #{} #{} check))
        (is (= :playing (mode m :partner)))
        (is (< (abs (- (first (partner-at m)) (x-of m))) 20))))
    (testing "the camera never jumps, and there's time enough"
      (dotimes [i 300]
        (go! m 1 (if (even? (quot i 9)) #{:b :right} #{:a :left}) (if (odd? (quot i 7)) #{:b :left} #{:a :right}) check))
      (is (every? #(<= -5 % 5) (map - (rest @tops) @tops)))
      (is (= 0 @late)))))

(deftest what-a-tall-level-has-to-be
  (let [rows (:rows {:rows (repeat 30 "................")})
        level #(tall/level {:metatiles forest/metatiles :legend forest/legend :rows %})]
    (is (= 30 (:height (level rows))))
    (is (thrown-with-msg? js/Error #"30 to 240 rows of 16" (level (rest rows))))
    (is (thrown-with-msg? js/Error #"30 to 240 rows of 16" (level (cons "..." rows))))
    (is (thrown-with-msg? js/Error #"isn't in the :legend" (level (cons "!..............." rows))))
    (is (thrown-with-msg? js/Error #":tall-levels and :levels together need an :mmc3"
                          (rt/program {:name "x" :initial :a :states [[:a {}]] :tiles forest/tiles :palettes pictures/palettes
                                       :metatiles forest/metatiles :levels {:l forest/level} :tall-levels {:t forest/climb}})))))

(deftest the-title-picture
  (is (<= (count title/tiles) 256))
  (let [m (frames/machine (:rom built))
        ;; the middle of the big Shroomie: nothing there moves
        middle (fn [] (let [pic (frames/picture m)] (vec (for [y (range 110 160), x (range 60 90)] (aget pic (+ x (* 256 y)))))))]
    (go! m 20 #{} #{})
    (let [drawn (frames/picture m), late (atom 0), frame (atom nil)]
      (go! m 300 #{} #{} #(do (when (= @frame (peek-at m :rt/frame)) (swap! late inc)) (reset! frame (peek-at m :rt/frame))))
      (is (= 0 @late))
      (is (not= (vec drawn) (vec (frames/picture m))) "things move"))
    (let [on-title (middle)]
      (go! m 2 #{:start} #{}) (go! m 30 #{} #{})
      (is (not= on-title (middle)))
      (testing "the game has its own tiles and colors back, after the last screen too"
        (let [before (vec (take (* 256 40) (frames/picture m)))]
            (poke! m :boss/state (raccoon-state :gone))
            (put! m forest/door 176) (go! m 200 #{} #{})
            (at-home! m)
            (is (= :won (state m)))
            (go! m 2 #{:start} #{}) (go! m 30 #{} #{})
            (is (= :title (state m)))
            (is (= on-title (middle)))
            (go! m 2 #{:start} #{}) (go! m 30 #{} #{})
            (is (= before (vec (take (* 256 40) (frames/picture m)))))
            (is (= :waiting (raccoon m)) "and the raccoon's back in his clearing"))))))

(deftest one-player-or-two
  (doseq [[presses wanted] {[] :absent
                            [:down] :playing
                            [:select] :playing
                            [:down :up] :absent
                            [:down :down :down] :playing}]
    (testing (str "after pressing " presses)
      (let [m (frames/machine (:rom built))
            sprite? #(< (peek-at m :oam (* 4 %)) 240)
            sprites (fn [] (count (filter sprite? (range 64))))
            spores (fn [] (count (filter #(and (sprite? %) (= pictures/spore (peek-at m :oam (inc (* 4 %))))) (range 64))))
            raccoon-sprites (fn [] (count (:sprites (nth art/raccoon (peek-at m :boss/pose)))))]
        (go! m 20 #{} #{})
        (doseq [button presses] (go! m 3 #{button} #{}) (go! m 3 #{} #{}))
        (is (= :title (state m)))
        (is (= (if (= wanted :playing) 4 0) (- (sprites) (+ 4 4 (spores) (raccoon-sprites)))) "the second mushroom is there if he's playing")
        (is (= (if (= wanted :playing) 99 83) (peek-at m :oam (if (= wanted :playing) 32 16))) "the acorn's by the choice")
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
    (let [m (both) late (atom 0) furthest (atom 0) drawing (atom 0)
          ;; (drawing the whole level, after both fall in a pit, takes several frames: the picture's off,
          ;; and the frame it comes back on in began with that)
          check #(do (swap! furthest max (x-of m))
                     (if (zero? (peek-at m :rt/ctrl)) (reset! drawing 2) (swap! drawing dec))
                     (when (and (zero? (peek-at m :rt/ready)) (neg? @drawing)) (swap! late inc)))]
      (dotimes [_ 22]
        (poke! m :player/safe 200) (poke! m :partner/safe 200)
        (go! m 2 #{:right :b} #{:right :b} check)
        (go! m 24 #{:right :a} #{:right} check)
        (go! m 20 #{:right} #{:right :a} check)
        (go! m 1 #{:right} #{:right :down} check)                 ; and rolling
        (go! m 20 #{:right :down :a} #{:right :down :a} check))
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
