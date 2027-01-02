(ns jukebox.tunes
  "The tunes in the jukebox. See cartridj.music for how they're written.")

(def ^:private instruments
  {:lead   {:duty 2 :volume [9 12 12 11 10 9 8 8 7] :end [4 3 2 1]}
   :chime  {:duty 0 :volume [10 8 7 6 5 4 4 3 3 2] :end [1]}
   :bass   {:end [0]}
   ;; the triangle can't fade, so this one's let go early, to hear each note start
   :pluck  {:volume [1 1 1 1 1 1 1 1 1 0]}
   :kick   {:drum [[10 15] [13 13] [14 9] [15 5] [15 2]]}
   :snare  {:drum [[5 13] [7 11] [6 8] [7 6] [7 4] [7 2] [7 1]]}
   :hat    {:drum [[2 6] [1 3] [1 1]]}})

(defn- chords
  "A bar for each chord, its three notes round and round in eighths."
  [& chords]
  (into [:chime]
        (for [[a b c] chords, note [a b c b a b c b]] [note 2])))

(defn- bass
  "A bar for each of these pairs: the low note, and the one it bounces up to."
  [& pairs]
  (into [:pluck]
        (for [[low high] pairs, n [[low 3] [low 1] [high 2] [low 2] [low 3] [low 1] [high 4]]] n)))

(def ^:private beat-bar (into [] cat (repeat 2 [[:kick 2] [:hat 2] [:snare 2] [:hat 2]])))
(def ^:private fill-bar [[:kick 2] [:hat 2] [:snare 2] [:hat 2] [:kick 2] [:snare 2] [:snare 1] [:snare 1] [:snare 2]])
(defn- drums [& bars] (into [] cat bars))

(def porch-light
  "Made up for testing: a few parts that are easy to tell apart."
  {:tempo 132
   :instruments instruments
   :patterns
   {:count-in {:triangle (bass [:c3 :c4] [:g2 :g3])
               :noise    (drums beat-bar fill-bar)}
    :verse    {:pulse1   [:lead
                          [:e4 3] [:g4 1] [:c5 4] [:b4 2] [:g4 2] [:a4 2] [:g4 2]
                          [:d4 3] [:g4 1] [:b4 6] [:rest 2] [:a4 2] [:b4 2]
                          [:c5 3] [:b4 1] [:a4 4] [:e4 2] [:a4 2] [:g4 2] [:e4 2]
                          [:f4 4] [:a4 4] [:g4 6] [:rest 2]]
               :pulse2   (chords [:c4 :e4 :g4] [:b3 :d4 :g4] [:a3 :c4 :e4] [:a3 :c4 :f4])
               :triangle (bass [:c3 :c4] [:g2 :g3] [:a2 :a3] [:f2 :f3])
               :noise    (drums beat-bar beat-bar beat-bar beat-bar)}
    :chorus   {:pulse1   [:lead
                          [:a4 2] [:c5 2] [:f5 4] [:e5 2] [:c5 4] [:rest 2]
                          [:b4 2] [:d5 2] [:g5 4] [:f5 2] [:d5 4] [:rest 2]
                          [:e5 3] [:d5 1] [:c5 2] [:g4 2] [:a4 3] [:b4 1] [:c5 4]
                          [:d5 4] [:b4 4] [:c5 6] [:rest 2]]
               :pulse2   (chords [:a3 :c4 :f4] [:b3 :d4 :g4] [:a3 :c4 :e4] [:b3 :d4 :g4])
               :triangle (bass [:f2 :f3] [:g2 :g3] [:a2 :a3] [:g2 :g3])
               :noise    (drums beat-bar beat-bar beat-bar fill-bar)}}
   :order [:count-in :verse :verse :chorus :chorus]
   :loop 1})                                         ; (the count-in is only for the start)

(def one-part
  "A plain list of notes for the triangle, each with its length in frames: what a
  song was before there were parts."
  (for [note [:c3 :e3 :g3 :c4 :g3 :e3 :d3 :f3 :a3 :d4 :a3 :f3]
        part [[note 12] [:rest 3]]]
    part))

(def all
  "[[name title song] ...], a title being 12 letters at most."
  [[:porch-light "PORCH LIGHT" porch-light]
   [:one-part "ONE PART" one-part]])
