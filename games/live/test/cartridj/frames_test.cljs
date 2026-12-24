(ns cartridj.frames-test
  "The headless frame runner: PNG files that read back as they were
  written, and Star Hopper's pictures against reference frames saved in
  live/test/frames. To save new reference frames after a change that's
  meant to change the pictures: UPDATE_FRAMES=1 npm run test:node, then
  look at the PNGs before committing them."
  (:require [cljs.test :refer [deftest is testing]]
            [cartridj.frames :as frames]
            [hopper.core :as hopper]))

(def ^:private fs (js/require "fs"))
(def ^:private os (js/require "os"))
(def ^:private path (js/require "path"))

(def reference-dir "live/test/frames")

(def update? (= "1" (.. js/process -env -UPDATE_FRAMES)))

(def hopper-script
  "Wait at the title, press Start, run right, then jump while running."
  [[30 #{}] [2 #{:start}] [60 #{:right}] [20 #{:a :right}]])

(deftest png-round-trip
  (let [m (frames/machine (:rom (hopper/build)))
        _ (frames/run! m [[40 #{}]])
        pic (frames/picture m)
        file (.join path (.mkdtempSync fs (.join path (.tmpdir os) "frames-")) "title.png")]
    (frames/write-png! file pic)
    (is (= 0 (frames/differences pic (frames/read-png file))))
    (testing "the picture isn't blank: the title screen has words on it"
      (is (< 1 (count (set (array-seq pic))))))))

(deftest script-counts-frames
  (let [m (frames/machine (:rom (hopper/build)))
        seen (atom [])]
    (is (= 5 (frames/run! m [[2 #{}] [3 #{:start}]] #(swap! seen conj %))))
    (is (= [1 2 3 4 5] @seen))))

(deftest hopper-reference-frames
  (let [m (frames/machine (:rom (hopper/build)))
        pics (frames/frames m hopper-script [30 92 112])
        results (frames/check-frames! pics reference-dir "hopper" update?)]
    (is (= #{30 92 112} (set (keys results))))
    (doseq [[n {:keys [differences written file]}] results]
      (when-not written
        (is (= 0 differences) (str "frame " n " differs from " file " in " differences " pixels"))))
    (testing "the frames differ from each other: title, running, jumping"
      (is (pos? (frames/differences (pics 30) (pics 92))))
      (is (pos? (frames/differences (pics 92) (pics 112)))))))
