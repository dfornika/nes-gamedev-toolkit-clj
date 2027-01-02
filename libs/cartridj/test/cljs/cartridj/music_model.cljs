(ns cartridj.music-model
  "What a song (see cartridj.music) should make the sound chip do, worked out from the
  song as it's written and not from the bytes the player reads, to check the player against."
  (:require [cartridj.harness :as harness]
            [cartridj.sound :as sound]))

(def parts [:pulse1 :pulse2 :triangle :noise])

(defn- events
  "What happens in a part: {step [:play note instrument]} or {step [:rest]}."
  [instruments part-name notes steps]
  (loop [[n & more] notes, now nil, at 0, out {}]
    (cond (nil? n) (if (seq notes) out {0 [:rest]})
          (keyword? n) (recur more (instruments n) at out)
          :else (let [[note length] n]
                  (recur more now (+ at length)
                         (assoc out at (cond (= :rest note) [:rest]
                                             (= :noise part-name) [:play nil (instruments note)]
                                             :else [:play note now])))))))

(defn- length [notes] (reduce + (map second (filter vector? notes))))

(defn- at-step
  "What happens in each part at step `s` of a song, counting on round its loop. nil after the end."
  [{:keys [instruments patterns order] back :loop :or {back 0}}]
  (let [read (into {} (for [[k p] patterns]
                        (let [steps (apply max (map length (vals p)))]
                          [k {:steps steps
                              :events (into {} (for [part parts] [part (events instruments part (get p part) steps)]))}])))
        forever (if (false? back) order (concat order (cycle (drop back order))))]
    ;; a lazy list with an entry for each step
    (mapcat (fn [k] (let [{:keys [steps events]} (read k)]
                      (for [s (range steps)]
                        (into {} (for [part parts :let [e (get-in events [part s])] :when e] [part e])))))
            forever)))

(defn- level [part {:keys [volume end drum duty] :or {volume [15] end [0] duty 2}} let-go? i]
  (let [v (cond drum (second (nth drum i [0 0]))
                let-go? (nth end i 0)
                :else (nth volume (min i (dec (count volume)))))]
    (case part
      :triangle (if (pos? v) 0xFF 0x80)
      :noise (+ 0x30 v)
      (+ (* 64 (if (and let-go? (>= i (count end))) :any duty)) 0x30 v))))

(defn- timer [part note]
  (if (= part :triangle) (sound/triangle-period (sound/note-hz note)) (sound/period (sound/note-hz note))))

(defn frames
  "A lazy list of what each channel should be doing in each frame from a song's first:
  {:pulse1 {:level n :timer n :started? bool} ... :noise {:level n :pitch n :started? bool}}.
  :level is the channel's first register (volume 0 in any duty is the same: silence)."
  [{:keys [tempo steps] :or {steps 4} :as song}]
  (let [per-frame (/ (Math/round (/ (* 65536 tempo steps) (* 60 60.0988))) 65536)]
    (letfn [(go [f coming playing]
              (lazy-seq
               ;; step s is on the first frame that's s steps or more after the first
               (let [due? (or (zero? f) (> (Math/floor (- (* (inc f) per-frame) (/ 1 65536)))
                                           (Math/floor (- (* f per-frame) (/ 1 65536)))))
                     over? (and due? (empty? coming))
                     now (when due? (first coming))
                     playing (into {} (for [part parts
                                            :let [[what note instrument] (get now part)
                                                  {:keys [let-go?] :as was} (playing part)]]
                                        [part (cond (= what :play) {:instrument instrument :note note :since f}
                                                    (and (= what :rest) was (not let-go?) (not= part :noise)) (assoc was :let-go? true :since f)
                                                    :else was)]))]
                 (when-not over?
                   (cons (into {} (for [part parts
                                        :let [{:keys [instrument note since let-go?]} (playing part)]]
                                    [part (if instrument
                                            (let [i (- f since), bits (level part instrument let-go? i)]
                                              (cond-> {:level (if (js/isNaN bits) :silent bits) :started? (and (= i 0) (not let-go?))}
                                                note (assoc :timer (timer part note))
                                                (and (:drum instrument) (< i (count (:drum instrument)))) (assoc :pitch (first (nth (:drum instrument) i)))))
                                            {:level :silent :started? false})]))
                         (go (inc f) (if due? (rest coming) coming) playing))))))]
      (go 0 (at-step song) {}))))

;; ---------------------------------------------------------------------------
;; What the player did

(def ^:private base {:pulse1 0x4000 :pulse2 0x4004 :triangle 0x4008 :noise 0x400C})

(defn listen!
  "Run one frame, and say what it left each channel doing, as `frames` does. (A
  channel's last register is what starts a note, so something's put there
  first that the player never writes, to see if it does.)"
  [{:keys [^js mem] :as m}]
  (let [before (into {} (for [part parts] [part (aget mem (+ 3 (base part)))]))]
    (doseq [part parts] (aset mem (+ 3 (base part)) 0xAA))
    (harness/frame! m)
    (into {} (for [part parts
                   :let [at #(aget mem (+ % (base part)))
                         started? (not= 0xAA (at 3))
                         _ (when-not started? (aset mem (+ 3 (base part)) (before part)))]]
               [part (cond-> {:level (at 0) :started? started?}
                       (= part :noise) (assoc :pitch (at 2))
                       (not= part :noise) (assoc :timer (+ (at 2) (* 256 (at 3))) :sweep (at 1)))]))))

(defn differences
  "How what was heard isn't what was expected (see `frames`), in words; nil if it's as it should be."
  [expected heard]
  (seq (for [part parts
             :let [e (expected part), h (heard part)
                   silent? (if (= part :triangle) (= 0x80 (:level h)) (= 0x30 (bit-and 0x3F (:level h))))]
             :when (not (and (= (:started? e) (:started? h))
                             (if (= :silent (:level e)) silent? (= (:level e) (:level h)))
                             (or (nil? (:timer e)) (= (:timer e) (:timer h)))
                             (or (nil? (:pitch e)) (= (:pitch e) (:pitch h)))))]
         [part :expected e :heard h])))
