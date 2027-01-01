(ns shroomie.sounds
  "Shroomie's sound effects, and the tune.")

(def sounds
  {:jump  {:channel :pulse1 :hz 180 :duty 2 :decay 4
           :sweep {:period 1 :shift 3 :up? true}}       ; boing
   :open  {:channel :pulse1 :hz 260 :duty 1 :decay 3
           :sweep {:period 2 :shift 4 :up? true}}       ; his cap, like an umbrella
   :throw {:channel :pulse1 :hz 700 :duty 0 :decay 5
           :sweep {:period 1 :shift 4 :up? false}}      ; whoosh
   :catch {:channel :pulse1 :hz 520 :duty 2 :decay 1}
   :acorn {:channel :pulse2 :hz 1180 :duty 1 :decay 2}
   :stomp {:channel :pulse1 :hz 420 :duty 2 :decay 3
           :sweep {:period 1 :shift 2 :up? false}}
   :spring {:channel :pulse1 :hz 140 :duty 2 :decay 7
            :sweep {:period 1 :shift 3 :up? true}}      ; boi-oi-oing
   :roll  {:channel :pulse1 :hz 240 :duty 0 :decay 5
           :sweep {:period 1 :shift 5 :up? true}}       ; off he goes
   :smash {:channel :noise :pitch 11 :decay 4}
   :hurt  {:channel :pulse1 :hz 300 :duty 3 :decay 6
           :sweep {:period 2 :shift 3 :up? false}}
   :join  {:channel :pulse2 :hz 660 :duty 2 :decay 5}
   :fall  {:channel :pulse1 :hz 500 :duty 1 :decay 9
           :sweep {:period 3 :shift 4 :up? false}}})

(def climb-tune
  "A waltz, for going up."
  (let [beat 13]
    (for [[note beats] [[:c3 1] [:e3 1] [:g3 1]  [:d3 1] [:f3 1] [:a3 1]  [:e3 1] [:g3 1] [:b3 1]  [:f3 1] [:a3 1] [:c4 1]
                        [:g3 1] [:b3 1] [:d4 1]  [:a3 1] [:c4 1] [:e4 1]  [:f4 1] [:d4 1] [:b3 1]  [:c4 2] [:rest 1]]
          part [[note (- (* beat beats) 3)] [:rest 3]]]
      part)))

(def hollow-tune
  "Dim and careful, for going down."
  (let [beat 11]
    (for [[note beats] [[:a2 1] [:e3 1] [:a3 1] [:c4 1]  [:b3 1] [:a3 1] [:e3 2]
                        [:f3 1] [:c3 1] [:f3 1] [:a3 1]  [:g3 1] [:f3 1] [:c3 2]
                        [:d3 1] [:a3 1] [:d4 1] [:f4 1]  [:e4 1] [:d4 1] [:a3 2]
                        [:e3 1] [:b3 1] [:e4 1] [:d4 1]  [:c4 1] [:b3 1] [:e3 2]]
          part [[note (- (* beat beats) 3)] [:rest 3]]]
      part)))

(def roofs-tune
  "Quick, and up to no good, for running about at night."
  (let [beat 8]
    (for [[note beats] [[:a2 1] [:a3 1] [:e3 1] [:a3 1]  [:c4 1] [:a3 1] [:e3 1] [:a3 1]
                        [:g2 1] [:g3 1] [:d3 1] [:g3 1]  [:b3 1] [:g3 1] [:d3 2]
                        [:f2 1] [:f3 1] [:c3 1] [:f3 1]  [:a3 1] [:f3 1] [:c3 1] [:f3 1]
                        [:e3 1] [:gs3 1] [:b3 1] [:e4 1]  [:d4 1] [:b3 1] [:gs3 1] [:rest 1]
                        [:a2 1] [:a3 1] [:c4 1] [:e4 2] [:c4 1] [:a3 2]
                        [:d3 1] [:a3 1] [:d4 1] [:f4 2] [:d4 1] [:a3 2]
                        [:e4 1] [:d4 1] [:c4 1] [:b3 1]  [:a3 1] [:gs3 1] [:b3 1] [:e3 1]
                        [:a3 2] [:e3 2] [:a2 2] [:rest 2]]
          part [[note (- (* beat beats) 2)] [:rest 2]]]
      part)))

(def tune
  (let [beat 15]
    (for [[note beats] [[:c3 1] [:g3 1] [:e3 1] [:g3 1]  [:c3 1] [:g3 1] [:e3 2]
                        [:f3 1] [:a3 1] [:c4 1] [:a3 1]  [:f3 1] [:a3 1] [:c4 2]
                        [:g3 1] [:b3 1] [:d4 1] [:b3 1]  [:g3 1] [:b3 1] [:d4 2]
                        [:e4 1] [:c4 1] [:g3 1] [:e3 1]  [:c3 2] [:rest 2]]
          part [[note (- (* beat beats) 3)] [:rest 3]]]  ; a gap, so each note is plucked
      part)))
