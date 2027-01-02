(ns cartridj.music-test
  "Songs in parts (cartridj.music): what the player tells the sound chip, frame by
  frame, against what the song says (cartridj.music-model)."
  (:require [cljs.test :refer [deftest is testing]]
            [cartridj.chr :as chr]
            [cartridj.harness :as harness]
            [cartridj.music :as music]
            [cartridj.music-model :as model]
            [cartridj.runtime :as rt]
            [cartridj.sound :as sound]
            [nes.machine :as machine]))

(def song
  {:tempo 150
   :instruments {:lead {:duty 1 :volume [6 12 9] :end [5 2]}
                 :hum  {:duty 3}
                 :bass {}
                 :tap  {:volume [1 1 1 0]}
                 :kick {:drum [[12 15] [14 8]]}
                 :hat  {:drum [[1 6]]}}
   :patterns {:a {:pulse1   [:lead [:e4 2] [:rest 2] [:rest 1] [:g4 3]]
                  :pulse2   [:hum [:a1 4] :lead [:c5 4]]                    ; (A1's as low as it goes)
                  :triangle [:bass [:a0 2] :tap [:a2 2] [:a2 2] :bass [:e5 2]]
                  :noise    [[:kick 2] [:hat 1] [:hat 1] [:kick 1] [:rest 3]]}
              :b {:pulse1   [:lead [:rest 2] [:d4 1] [:rest 1]]}           ; the others are let go
              :long {:pulse2 [:hum [:c4 200] [:rest 100] [:e4 97]]}}       ; more than a byte can say at once
   :order [:a :b :b :a :a]                        ; (a rest after a rest doesn't let go twice)
   :loop 1})

(defn- game [songs]
  (rt/program {:name "music.nes" :tiles [chr/blank] :palettes (vec (repeat 32 0x0F)) :songs songs
               :initial :on
               :states [[:on {:enter [(rt/play-song :it)]
                              :update [(rt/when-pressed :start (rt/play-song :it))
                                       (rt/when-pressed :b (rt/stop-music))]}]]}))

(defn- playing
  "A game with these songs, about to play the first frame of the one called :it."
  [songs]
  (doto (harness/boot! (harness/console (game songs))) (harness/frame!)))

(defn- wrong
  "The first place where the next `n` frames aren't as they should be, or nil."
  [m expected n]
  (first (keep-indexed (fn [f e] (when-let [d (model/differences e (model/listen! m))] [:frame f d]))
                       (take n expected))))

(deftest plays-what-is-written
  (is (nil? (wrong (playing {:it song}) (model/frames song) 1200)) "four parts, and several times round the loop")
  (testing "long notes, and at other tempos"
    (doseq [[tempo steps] [[60 1] [97 3] [200 4] [890 4]]
            :let [s (assoc song :order [:long :a] :tempo tempo :steps steps)]]
      (is (nil? (wrong (playing {:it s}) (model/frames s) 1500)) (str tempo " beats a minute")))))

(deftest low-notes-are-not-muted
  (let [m (playing {:it song}) heard (repeatedly 30 #(model/listen! m))]
    (is (every? #(= 8 (get-in % [:pulse2 :sweep])) heard) "a sweep register of 0 would silence notes under 110 Hz")))

(deftest keeps-the-tempo
  (let [s {:tempo 133 :instruments {:hat {:drum [[1 6]]}} :patterns {:a {:noise [[:hat 4]]}} :order [:a]}
        m (playing {:it s})
        beats (count (filter #(get-in % [:noise :started?]) (repeatedly 3605 #(model/listen! m))))]
    (is (= 133 beats) "133 beats in a minute, which is 3606 frames (the last of them has the next beat)")))

(deftest catches-up
  (let [expected (vec (take 400 (model/frames song))), skip! (fn [m n] (harness/poke-at! m :rt/frame (bit-and 0xFF (+ n (harness/peek-at m :rt/frame)))))]
    (doseq [late-at [1 7 8 30 31 100]]
      (let [m (playing {:it song})]
        (is (nil? (wrong m expected late-at)))
        (skip! m 1)                                ; the count's gone up by two
        (model/listen! m)
        (is (nil? (wrong m (drop (+ late-at 2) expected) 200)) (str "a frame missed after " late-at))))
    (testing "but not a long way"
      (let [m (playing {:it song})]
        (wrong m expected 10)
        (skip! m 90)
        (model/listen! m)
        (is (nil? (wrong m (drop 13 expected) 200)))))))

(deftest stops-and-starts
  (let [m (playing {:it song}), silent? (fn [heard] (nil? (model/differences (zipmap model/parts (repeat {:level :silent :started? false})) heard)))]
    (is (nil? (wrong m (model/frames song) 50)))
    (harness/hold! m :b) (model/listen! m) (harness/hold! m)
    (is (every? silent? (repeatedly 20 #(model/listen! m))) "every channel's silent from the next frame")
    (harness/hold! m :start) (model/listen! m) (harness/hold! m)
    (is (nil? (wrong m (model/frames song) 300)) "from the beginning")
    (harness/hold! m :start) (model/listen! m) (harness/hold! m)
    (is (nil? (wrong m (model/frames song) 300)) "and again, without stopping it first"))
  (testing "a song that doesn't loop"
    (let [s (assoc song :loop false), m (playing {:it s}), all (model/frames s)]
      (is (< 100 (count all) 1000))
      (is (nil? (wrong m all (count all))))
      (model/listen! m)
      (is (zero? (harness/peek-at m :music/on)))
      (is (every? #(nil? (model/differences (zipmap model/parts (repeat {:level :silent :started? false})) %))
                  (repeatedly 20 #(model/listen! m)))))))

(def ^:private effects
  {:pulse1 {:channel :pulse1 :hz 220 :decay 2 :sweep {:period 2 :shift 3 :up? true}}
   :pulse2 {:channel :pulse2 :hz 110 :duty 1 :volume 7 :length 2}
   :noise  {:channel :noise :pitch 13 :decay 8}})

(defn- with-effect
  "A game with `songs` where A plays `effect`, about to play the first frame of :it if `play?`."
  [effect songs play?]
  (rt/program {:name "effects.nes" :tiles [chr/blank] :palettes (vec (repeat 32 0x0F)) :songs songs
               :initial :on
               :states [[:on {:enter [(when play? (rt/play-song :it))]
                              :update [(rt/when-pressed :a (music/play-effect effect))
                                       (rt/when-pressed :start (rt/play-song :it))
                                       (rt/when-pressed :b (rt/stop-music))]}]]}))

(defn- registers-of [{:keys [^js mem]} channel]
  (let [at ({:pulse1 0x4000 :pulse2 0x4004 :noise 0x400C} channel)] (mapv #(aget mem (+ at %)) (range 4))))

(defn- during
  "Check the frames of an effect that's just been played: it's let alone, and the other
  channels play on. Returns the frame after the last of them, when the music's back."
  [m {:keys [channel] :as effect} expected from]
  (let [n (sound/frames effect)]
    (doseq [f (range from (+ from (dec n)))]
      (let [heard (model/listen! m)]
        (when-not (= (sound/registers effect) (registers-of m channel))
          (is (= (sound/registers effect) (registers-of m channel)) (str channel " frame " f)))
        (when-let [d (seq (remove #(= channel (first %)) (model/differences (nth expected f) heard)))]
          (is (nil? d) (str "the others, frame " f)))))
    (+ from (dec n))))

(deftest effects-borrow-a-channel
  (let [expected (vec (take 400 (model/frames song)))]
    (doseq [[channel effect] effects
            :let [built (with-effect effect {:it song} true)]
            at [0 1 5 13 26 41 54 83 120]]
      (let [m (doto (harness/boot! (harness/console built)) (harness/frame!))]
        (is (nil? (wrong m expected at)))
        (harness/hold! m :a)
        (is (every? #(= channel (first %)) (model/differences (nth expected at) (model/listen! m))))
        (is (= (sound/registers effect) (registers-of m channel)) "it's started at once")
        (harness/hold! m)
        (let [back (during m effect expected (inc at))
              heard (model/listen! m)]
          (is (:started? (heard channel)) "the channel's started again for the music")
          (is (nil? (model/differences (assoc-in (nth expected back) [channel :started?] true) heard))
              (str channel " after an effect at " at ": the note's as far along as it would have been"))
          (is (nil? (wrong m (drop (inc back) expected) 60)) "and on as if nothing happened, for more than a pattern"))))))

(deftest effects-without-a-song
  (let [effect (:pulse1 effects)
        m (harness/boot! (harness/console (with-effect effect {:it song} false)))]
    (harness/frames! m 3)
    (harness/press! m :a)
    (harness/frames! m 100)
    (is (= (sound/registers effect) (registers-of m :pulse1)) "nobody touches it")
    (harness/press! m :start)
    (is (= 0x30 (bit-and 0x30 (first (registers-of m :pulse1)))) "its time's long up: the song has the channel")
    (testing "stopping or starting the song doesn't cut it off"
      (doseq [button [:b :start]]
        (harness/frames! m 50)
        (harness/press! m :a)
        (harness/press! m button)
        (harness/frames! m 3)
        (is (= (sound/registers effect) (registers-of m :pulse1)))))))

(deftest effects-last-as-long-as-we-think
  ;; on a whole console, with its sound chip: when does each go quiet?
  (doseq [effect (concat (vals effects)
                         [{:channel :pulse1 :hz 587 :volume 3 :length 5} {:channel :pulse2 :hz 440 :decay 0}
                          {:channel :pulse1 :hz 440 :volume 9} {:channel :noise :pitch 3 :decay 15}
                          {:channel :pulse1 :hz 440 :decay 15 :length 8}])]
    (let [m (machine/create (js/Uint8Array.from (clj->js (:rom (with-effect effect {:it song} false)))))
          low (atom 9) high (atom -9), n (sound/frames effect)
          moved (fn [] (reset! low 9) (reset! high -9) (machine/frame! m) (> (- @high @low) 1e-6))]
      (machine/set-sink! m (fn [l _] (swap! low min l) (swap! high max l)))
      (dotimes [_ 8] (machine/frame! m))
      (machine/button! m 1 :a true)
      (let [heard (vec (repeatedly (+ n 12) moved))
            start (.indexOf heard true), end (.lastIndexOf (to-array heard) true)
            lasted (inc (- end start))]
        (is (<= (- n 2) lasted (inc n)) (str (pr-str effect) " lasts " lasted " pictures; we say " n))))))

(deftest plain-lists-sound-the-same
  (let [tune [[:c3 10] [:rest 3] [:e3 255] [:g3 1] [:g3 2] [:rest 40]]
        before (playing {:it tune}), after (playing {:it tune :other song})
        heard (fn [m] (let [{:keys [level timer]} (:triangle (model/listen! m))] (if (= 0x80 level) :silent timer)))]
    (is (not (contains? (:symbols before) :music/order)) "the small player, with only lists")
    (is (contains? (:symbols after) :music/order))
    (is (= (vec (repeatedly 700 #(heard before))) (vec (repeatedly 700 #(heard after)))))))

(deftest mistakes
  (let [with (fn [& path+value] (let [s (assoc-in song (butlast path+value) (last path+value))] #(music/data {:it s})))]
    (doseq [[message go] {#"needs a :tempo" (with :tempo nil)
                          #"more than a step a frame" (with :tempo 2000)
                          #"aren't the same length" (with :patterns :a :pulse1 [:lead [:e4 3]])
                          #"no instrument :tuba" (with :patterns :a :pulse1 [:tuba [:e4 8]])
                          #"What plays" (with :patterns :a :pulse1 [[:e4 8]])
                          #"out of reach for :pulse1" (with :patterns :a :pulse1 [:lead [:a0 8]])
                          #"every note is a drum" (with :patterns :a :noise [:kick [:e4 8]])
                          #"noise channel plays drums" (with :patterns :a :noise [[:lead 8]])
                          #"is for the noise channel" (with :patterns :a :pulse1 [:kick [:e4 8]])
                          #"volumes from 0 to 15" (with :instruments :lead :volume [16])
                          #":duty is 0 to 3" (with :instruments :lead :duty 4)
                          #"A note is like" (with :patterns :a :pulse1 [:lead [:e4 0]])
                          #"The parts of a pattern are" (with :patterns :a :piano [:lead [:e4 8]])
                          #"no pattern :c" (with :order [:a :c])
                          #"needs an :order" (with :order [])
                          #":loop is a place" (with :loop 5)}]
      (is (thrown-with-msg? js/Error message (go))))))
