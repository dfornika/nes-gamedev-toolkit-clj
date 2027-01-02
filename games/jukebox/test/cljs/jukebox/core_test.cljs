(ns jukebox.core-test
  "Plays the jukebox's tunes, and presses its buttons (see cartridj.harness)."
  (:require [cljs.test :refer [deftest is]]
            [cartridj.harness :as harness]
            [cartridj.music-model :as model]
            [jukebox.core :as jukebox]
            [jukebox.tunes :as tunes]))

(def built (delay (jukebox/build)))

(defn- jukebox [] (harness/boot! (harness/console @built)))

(deftest the-tune-is-played-as-written
  (let [m (doto (jukebox) (harness/frame!))]
    (is (nil? (first (keep-indexed (fn [f expected] (when-let [d (model/differences expected (model/listen! m))] [:frame f d]))
                                   (take 4000 (model/frames tunes/porch-light)))))
        "all of it, and round again: more than a minute")))

(defn- row [m part] (vec (for [i (range 3)] (aget ^js (:vram m) (+ 0x2000 (* 32 (+ jukebox/first-row (* 2 part))) 20 i)))))

(deftest buttons
  (let [m (doto (jukebox) (harness/frames! 3))
        channels #(aget ^js (:mem m) 0x4015)
        on (row m 0)]
    (is (= 0x0F (channels)))
    (harness/press! m :down) (harness/press! m :a)
    (is (= 2r1101 (channels)) "the second part off")
    (is (not= on (row m 1)))
    (is (= on (row m 0) (row m 2) (row m 3)))
    (harness/press! m :b)
    (is (= 2r0010 (channels)) "only that one")
    (harness/press! m :b)
    (is (= 2r1111 (channels)) "all of them")
    (harness/press! m :up) (harness/press! m :up) (harness/press! m :a)
    (is (= 2r0111 (channels)) "up from the top is the bottom")
    (harness/press! m :start)
    (is (= 0 (harness/peek-at m :music/on)))
    (harness/press! m :start)
    (is (= 1 (harness/peek-at m :music/on)))
    (doseq [[button n] [[:right 0] [:right 1] [:left 1] [:right 2]]]
      (harness/press! m button)
      (is (= n (harness/peek-at m :effect))))
    (harness/press! m :select)
    (is (= 1 (harness/peek-at m :tune)))
    (is (= (get (:labels m) :song/one-part) (harness/word-at m :music/start)))
    (harness/press! m :select)
    (is (= (get (:labels m) :song/porch-light) (harness/word-at m :music/start)))))

(deftest it-takes-little-time
  (let [m (doto (jukebox) (harness/frames! 2))
        time #(:update (harness/frame! m))
        with (doall (repeatedly 4000 time))
        without (do (harness/press! m :start) (harness/frames! m 2) (apply min (repeatedly 20 time)))
        [most mean] [(- (apply max with) without) (- (/ (reduce + with) (count with)) without)]]
    (println "The music takes" most "cycles at most and" (Math/round mean) "on average, of a frame's 29780")
    (is (< most 1800))
    (is (< mean 700))))
