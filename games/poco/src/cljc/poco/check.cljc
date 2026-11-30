(ns poco.check
  "Looking over the map for mistakes, in words that say which screen and
  which blocks (columns 0 to 15 across, rows 0 to 14 down):

    (poco.check/report)             ; prints them, or says all's well
    clojure -T:build check          ; the same, from a terminal
    (poco.check/problems)           ; the list, as strings

  What it looks for: exits with no way back, gaps that don't line up with the
  gap on the other side (so you'd arrive in a wall), doors that go nowhere or
  that arrive in a wall, doors in the map that no :door leads through, and
  pickups that aren't where the map draws them.

  (Leaving a gap in a border with no exit is allowed: you just can't walk out.)"
  (:require [clojure.string :as str]
            [poco.art :as art]
            [poco.world :as world]))

(def ^:private by-name (into {} world/screens))

(def ^:private opposite {:left :right, :right :left, :up :down, :down :up})

(defn- kind-at
  "The kind of the block at column c, row r of screen `name`'s map."
  [name c r]
  (get-in art/metatiles [(get world/legend (get-in (vec (:rows (by-name name))) [r c])) :kind] :empty))

(defn- free? [name c r] (not (#{:solid :sign} (kind-at name c r))))

(defn- edge-gap
  "The places along screen `name`'s `edge` (:left :right :up :down) where the
  player could walk through: the rows (for left and right) or columns (for
  up and down) of the blocks on that edge that aren't solid."
  [name edge]
  (vec (case edge
         :left  (filter #(free? name 0 %) (range 1 15))
         :right (filter #(free? name 15 %) (range 1 15))
         :up    (filter #(free? name % 1) (range 16))   ; (row 0 is the bar)
         :down  (filter #(free? name % 14) (range 16)))))

(defn- spans
  "Numbers as ranges in words: [3 4 5 9] is \"3 to 5, 9\"."
  [ns]
  (str/join ", " (for [run (reduce (fn [runs n] (if (and (seq runs) (= (dec n) (peek (peek runs))))
                                                  (conj (pop runs) (conj (peek runs) n))
                                                  (conj runs [n])))
                                   [] (sort ns))]
                   (if (= 1 (count run)) (str (first run)) (str (first run) " to " (peek run))))))

(defn- along
  "\"rows 1 to 3\" or \"column 7\": which of the `ns` along `edge`."
  [edge ns]
  (let [noun (if (#{:left :right} edge) "row" "column")]
    (if (seq ns)
      (str noun (when (or (> (count ns) 1) (seq (rest ns))) "s") " " (spans ns))
      (str "no " noun "s"))))

(defn- exit-problems []
  (for [[name {:keys [exits]}] world/screens
        [edge to] exits
        problem (if-not (by-name to)
                  [(str name " " edge " exit goes to " to ", which isn't a screen")]
                  (let [back (get-in by-name [to :exits (opposite edge)])
                        here (edge-gap name edge)
                        there (edge-gap to (opposite edge))
                        lost (remove (set there) here)]
                    (concat
                     (when-not (= name back)
                       [(str name "'s " edge " exit goes to " to ", but " to "'s " (opposite edge) " exit "
                             (if back (str "goes to " back) "doesn't exist") ": there's no way back")])
                     (when (seq lost)
                       [(str "Leaving " name " by its " edge " edge, the open " (along edge here)
                             " arrive in " to "'s " (opposite edge) " edge, where only " (along edge there)
                             (if (> (count there) 1) " are" " is") " open: " (along edge lost) (if (> (count lost) 1) " arrive" " arrives") " in a wall")]))))]
    problem))

(defn- feet-blocked?
  "Are the player's feet, with their top left at x y in screen `name`, in something solid?"
  [name x y]
  (boolean (some (fn [[dx dy]] (not (free? name (quot (+ x dx) 16) (quot (+ y dy) 16))))
                 [[3 26] [12 26] [3 31] [12 31]])))

(defn- door-blocks [name]
  (for [[r row] (map-indexed vector (:rows (by-name name)))
        [c ch] (map-indexed vector row)
        :when (= :door (get-in art/metatiles [(get world/legend ch) :kind]))]
    [c r]))

(defn- door-problems []
  (concat
   (for [[name screen] world/screens
         :let [ds (world/doors screen) blocks (door-blocks name)]
         problem
         (concat
          (when (and (empty? ds) (seq blocks))
            [(str name " has door blocks at " (pr-str (vec blocks)) " (column, row) but no :door to say where they lead")])
          (when (and (seq ds) (empty? blocks))
            [(str name " has a :door but no door block (d) to walk into")])
          (when (some #(and (:at %) (not (some #{(:at %)} blocks))) ds)
            (for [{:keys [at]} ds :when (and at (not (some #{at} blocks)))]
              (str name " has a door at column " (first at) ", row " (second at) ", but the map draws no door block (d) there")))
          (when (and (seq ds) (some (complement :at) ds))
            (let [named (set (keep :at ds))
                  left (remove named blocks)]
              (when (empty? left)
                [(str name " has a :door with no :at, but every door block is named by another")])))
          (when (and (> (count ds) 1) (some (complement :at) ds) (> (count (remove :at ds)) 1))
            [(str name " has more than one door with no :at: say which block each is in")])
          (when (seq ds)
            (let [named (set (keep :at ds))
                  loose (remove named blocks)]
              (when (and (every? :at ds) (seq loose))
                [(str name " has door blocks at " (pr-str (vec loose)) " (column, row) that no :door is at")]))))]
     problem)
   (for [[name screen] world/screens
         {:keys [to x y] :as door} (world/doors screen)
         problem (cond
                   ;; the cave: leaving it puts the player at `world/cave-mouth`, which must be this door's screen
                   (= to :cave)
                   (let [{mouth :screen mx :x my :y} world/cave-mouth]
                     (concat
                      (when-not (= name mouth)
                        [(str name "'s door goes to the cave, which comes out in " mouth " (world/cave-mouth)")])
                      (when (and (= name mouth) (feet-blocked? mouth mx my))
                        [(str "the cave comes out at x " mx ", y " my " in " mouth ", which is in a wall")])))
                   (not (by-name to)) [(str name "'s door goes to " to ", which isn't a screen")]
                   :else
                   (concat
                    (when (feet-blocked? to x y)
                      [(str name "'s door puts the player at x " x ", y " y " in " to ", which is in a wall (block column "
                            (quot (+ x 7) 16) ", row " (quot (+ y 28) 16) ")")])
                    (when-not (some #(= name (:to %)) (world/doors (by-name to)))
                      [(str name "'s door goes to " to ", but " to "'s doors don't come back"
                            (when-let [others (seq (map :to (world/doors (by-name to))))]
                              (str " (they go to " (apply str (interpose ", " others)) ")")))])))]
     problem)))

(defn- pickup-problems []
  (for [[name {:keys [pickup]}] world/screens
        :when pickup
        :let [[c r] (:at pickup)
              kind (kind-at name c r)]
        :when (not= :pickup kind)]
    (str name "'s " (:item pickup) " is at column " c ", row " r ", but the map draws " (pr-str (get-in (vec (:rows (by-name name))) [r c]))
         " there, which isn't a pickup (s)")))

(defn- bar-problems []
  (for [[name {:keys [rows]}] world/screens
        :when (not= (first rows) world/bar-row)]
    (str name "'s first row of the map is " (pr-str (first rows)) ", but it's the black bar at the top of the screen (for the hearts): it has to be " (pr-str world/bar-row))))

(defn problems
  "Everything wrong with the map, as sentences (an empty list if nothing is)."
  []
  (vec (concat (bar-problems) (exit-problems) (door-problems) (pickup-problems))))

(defn report
  "Print `problems`, or say there aren't any."
  []
  (let [ps (problems)]
    (if (empty? ps)
      (println "The map looks fine: every exit has a way back and lines up, and the doors and pickups are where they should be.")
      (do (println (count ps) "thing(s) to look at in the map:")
          (doseq [p ps] (println " -" p))))
    (count ps)))
