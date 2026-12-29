(ns asset-tools.midi-test
  "Writes MIDI files with Java's own MIDI library, and reads them back."
  (:require [asset-tools.midi :as midi]
            [cartridj.sound :as sound]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import [java.io File]
           [javax.sound.midi MetaMessage MidiEvent MidiSystem Sequence ShortMessage]))

(defn- meta-event [type bytes tick]
  (MidiEvent. (MetaMessage. type (byte-array (map unchecked-byte bytes)) (count bytes)) tick))

(defn- file-with
  "A MIDI file, 480 ticks a beat. Each track is {:name :channel :notes [[pitch start length] ...]}, in beats."
  [{:keys [bpm signature] :or {bpm 120}} & tracks]
  (let [s (Sequence. Sequence/PPQ 480)
        us (long (/ 6e7 bpm))
        head (.createTrack s)
        ticks #(long (* 480 %))]
    (.add head (meta-event 0x51 [(bit-shift-right us 16) (bit-shift-right us 8) us] 0))
    (when signature (.add head (meta-event 0x58 signature 0)))
    (doseq [{:keys [name channel notes]} tracks
            :let [t (.createTrack s)]]
      (when name (.add t (meta-event 0x03 (.getBytes ^String name) 0)))
      (doseq [[pitch start length] notes]
        (.add t (MidiEvent. (ShortMessage. ShortMessage/NOTE_ON (dec (or channel 1)) pitch 100) (ticks start)))
        ;; (a key coming up written the other way: down, with no force)
        (.add t (MidiEvent. (ShortMessage. ShortMessage/NOTE_ON (dec (or channel 1)) pitch 0) (ticks (+ start length))))))
    (doto (File/createTempFile "tune" ".mid") (.deleteOnExit) (->> (MidiSystem/write s 1)))))

(defn- tune
  ([file] (tune file {}))
  ([file opts] (midi/tune (midi/read-file file) opts)))

(defn- frames [notes] (reduce + (map second notes)))
(defn- report [result] (str/join "\n" (:report result)))

(deftest a-scale
  (let [{:keys [notes] :as result} (tune (file-with {} {:notes [[60 0 1] [62 1 1] [64 2 1/2] [69 3 1]]}))]
    (is (= [:c4 :d4 :e4 :rest :a4] (map first notes)))
    (is (= [30 30 15 15 30] (map second notes)) "half a second a beat")
    (is (= 120 (frames notes)) "a bar of 4/4")
    (is (str/includes? (report result) "4 notes, 1 bar, 2.0 seconds, 4/4 at 120 beats a minute"))
    (is (seq (sound/song notes)) "the game can play it")))

(deftest time-doesnt-drift
  (testing "100 bars of a tempo that isn't a whole number of frames"
    (let [{:keys [notes]} (tune (file-with {:bpm 133} {:notes (for [i (range 400)] [(+ 60 (mod i 2)) i 1])}))
          exact (* 60.0988 400 (/ 60.0 133))]
      (is (< (abs (- exact (frames notes))) 1)))))

(deftest one-note-at-a-time
  (testing "of a chord, even one played a little unevenly, the highest is kept"
    (let [{:keys [notes] :as result} (tune (file-with {} {:notes [[60 0 2] [64 0.02 2] [67 0.05 2] [72 2 2]]}))]
      (is (= [:g4 :c5] (map first notes)))
      (is (= 120 (frames notes)))
      (is (str/includes? (report result) "1 chord (in bar 1)"))))
  (testing "a note that's still held when the next starts ends there, and that's no chord"
    (let [{:keys [notes] :as result} (tune (file-with {} {:notes [[60 0 1.3] [62 1 3]]}))]
      (is (= [[:c4 30] [:d4 90]] notes))
      (is (not (str/includes? (report result) "chord")))))
  (testing "the same note twice is two notes"
    (is (= [[:c4 28] [:rest 2] [:c4 90]] (:notes (tune (file-with {} {:notes [[60 0 1] [60 1 3]]})))))))

(deftest looping
  (testing "whole bars, from the one with the first note"
    (let [{:keys [notes] :as result} (tune (file-with {} {:notes [[60 9 1] [62 12 1]]}))]
      (is (= [[:rest 30] [:c4 30] [:rest 61] [:d4 30] [:rest 90]] notes)
          "(the NES draws 60.0988 frames a second, so now and then there's one more)")
      (is (str/includes? (report result) "Left out 2 empty bars"))))
  (testing "a last note let go of late doesn't add a bar"
    (is (= 120 (frames (:notes (tune (file-with {} {:notes [[60 0 4.1]]})))))))
  (testing "3/4"
    (is (= 90 (frames (:notes (tune (file-with {:signature [3 2 24 8]} {:notes [[60 0 1]]}))))))))

(deftest quantizing
  (let [file (file-with {} {:notes [[60 0.06 0.8] [62 1.04 0.1] [64 1.93 2]]})]
    (is (not= 0 (count (filter #{:rest} (map first (:notes (tune file)))))))
    (is (= [[:c4 23] [:rest 7] [:d4 8] [:rest 22] [:e4 60]] (:notes (tune file {:quantize 16})))
        "on the nearest sixteenth, and no shorter than one")))

(deftest pitches
  (testing "a long note is split, as a song's notes last 255 frames at most"
    (is (= [[:a4 255] [:a4 226]] (:notes (tune (file-with {} {:notes [[69 0 16]]}))))))
  (testing "too low"
    (let [{:keys [notes] :as result} (tune (file-with {} {:notes [[19 0 4]]}))]
      (is (= [:g1] (map first notes)))
      (is (str/includes? (report result) "too low"))
      (is (seq (sound/song notes)))))
  (is (= [:c3] (map first (:notes (tune (file-with {} {:notes [[60 0 4]]}) {:transpose -12}))))))

(deftest choosing-a-track
  (let [file (file-with {} {:name "Beat" :channel 10 :notes [[36 0 1]]}
                        {:name "Lead" :channel 1 :notes [[72 0 4]]}
                        {:name "Bass" :channel 2 :notes [[36 0 4]]})
        first-note (fn [opts] (ffirst (:notes (tune file opts))))]
    (is (= :c5 (first-note {})) "not the drums")
    (is (= :c2 (first-note {:part "bass"}) (first-note {:part 3})))
    (is (str/includes? (report (tune file)) "Not played: \"Beat\", \"Bass\""))
    (is (thrown-with-msg? Exception #"no track \"Flute\". It has: 1 \"Beat\" \(drums\), 2 \"Lead\"" (first-note {:part "Flute"}))))
  (is (thrown-with-msg? Exception #"no notes" (tune (file-with {})))))
