(ns asset-tools.midi
  "Turns a MIDI file into a tune the NES can play: notes for
  cartridj.sound/song, [[:c4 30] [:rest 10] ...], each with how many
  frames it lasts.

  A MIDI file isn't sound. It's a list of which keys went down and came up,
  and when, which is just what's needed here. Three things have to change
  on the way:

  - One note at a time. An NES channel can't play a chord, so of notes
    that start together the highest is kept; and a note ends when the next
    one starts.
  - Time in frames. The game changes notes 60 times a second, so each note
    starts on the nearest frame. (Rounded from the start of the tune every
    time, so the errors never add up.)
  - A loop. The tune starts at the bar with its first note, and goes round
    at the end of the bar with its last.

  `tune` does it, and says what it had to change. Java reads the file
  (javax.sound.midi)."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [javax.sound.midi MetaMessage MidiSystem Sequence ShortMessage]))

(def ^:private frames-per-second 60.0988)

;; ---------------------------------------------------------------------------
;; Reading the file

(defn- number [bytes] (reduce (fn [n b] (+ (* 256 n) (bit-and b 0xFF))) 0 bytes))

(defn- event
  "A MIDI event as a map, or nil if it's not one we use."
  [e]
  (let [tick (.getTick e), m (.getMessage e)]
    (cond
      (instance? MetaMessage m)
      (let [data (.getData ^MetaMessage m)]
        (case (.getType ^MetaMessage m)
          0x03 {:type :name :name (str/trim (String. data "UTF-8"))}
          0x51 {:type :tempo :tick tick :us-per-beat (number data)}
          0x58 {:type :signature :tick tick :beats (aget data 0) :unit (bit-shift-left 1 (aget data 1))}
          nil))
      (instance? ShortMessage m)
      (let [^ShortMessage m m, pitch (.getData1 m), on {:tick tick :channel (inc (.getChannel m)) :pitch pitch}]
        (condp = (.getCommand m)
          ;; a key going down with no force is another way to say it came up
          ShortMessage/NOTE_ON (assoc on :type (if (pos? (.getData2 m)) :down :up))
          ShortMessage/NOTE_OFF (assoc on :type :up)
          nil)))))

(defn- notes
  "[{:pitch :start :end} ...], in ticks, from one channel's key events. A key
  that never comes up is held until `end`."
  [events end]
  (let [{:keys [held done]}
        (reduce (fn [{:keys [held] :as state} {:keys [type tick pitch]}]
                  (let [start (held pitch)
                        state (if start
                                (-> state (update :held dissoc pitch)
                                    (update :done conj {:pitch pitch :start start :end tick}))
                                state)]
                    (if (= type :down) (assoc-in state [:held pitch] tick) state)))
                {:held {} :done []} events)]
    (->> (for [[pitch start] held] {:pitch pitch :start start :end end})
         (into done)
         (filter #(< (:start %) (:end %)))
         (sort-by (juxt :start :pitch))
         vec)))

(defn read-file
  "A MIDI file as data: {:ticks-per-beat, :tempos [{:tick :us-per-beat}],
  :signature {:beats :unit}, :tracks [{:name :channel :drums? :notes}]}, with
  the notes' times in ticks. A track that uses several channels counts as
  several tracks. Channel 10 is for drums."
  [file]
  (let [sequence (MidiSystem/getSequence (io/file file))
        _ (when-not (= Sequence/PPQ (.getDivisionType sequence))
            (throw (ex-info (str file " counts time in film frames, not beats. Export it with a tempo.") {:file (str file)})))
        end (.getTickLength sequence)
        tracks (for [track (.getTracks sequence)]
                 (keep event (map #(.get track %) (range (.size track)))))
        all (apply concat tracks)
        of-type (fn [type events] (filter #(= type (:type %)) events))]
    {:ticks-per-beat (.getResolution sequence)
     :tempos (let [tempos (sort-by :tick (map #(select-keys % [:tick :us-per-beat]) (of-type :tempo all)))]
               (vec (if (= 0 (:tick (first tempos))) tempos (cons {:tick 0 :us-per-beat 500000} tempos))))
     :signature (select-keys (or (first (of-type :signature all)) {:beats 4 :unit 4}) [:beats :unit])
     :tracks (vec (for [events tracks
                        :let [keys (filter :channel events)]
                        channel (sort (distinct (map :channel keys)))
                        :let [ns (notes (filter #(= channel (:channel %)) keys) end)]
                        :when (seq ns)]
                    {:name (:name (first (of-type :name events)))
                     :channel channel
                     :drums? (= 10 channel)
                     :notes ns}))}))

;; ---------------------------------------------------------------------------
;; Making a tune of it

(defn- frame-at
  "A function from ticks to frames, for a file's tempos."
  [{:keys [ticks-per-beat tempos]}]
  (let [;; each tempo, with the seconds gone by when it starts
        marks (reduce (fn [marks {:keys [tick us-per-beat]}]
                        (let [{from :tick us :us-per-beat at :at :or {from 0 us 0 at 0}} (peek marks)]
                          (conj marks {:tick tick :us-per-beat us-per-beat
                                       :at (+ at (/ (* (- tick from) us) (* 1e6 ticks-per-beat)))})))
                      [] tempos)]
    (fn [tick]
      (let [{from :tick us :us-per-beat at :at} (last (take-while #(<= (:tick %) tick) marks))]
        (Math/round (* frames-per-second (+ at (/ (* (- tick from) us) (* 1e6 ticks-per-beat)))))))))

(defn- on-grid
  "The notes moved to the nearest of `per-bar` steps of a whole note (16
  for sixteenths), and at least one step long."
  [notes {:keys [ticks-per-beat]} per-whole]
  (let [step (/ (* 4 ticks-per-beat) per-whole)
        snap #(* step (Math/round (double (/ % step))))]
    (for [{:keys [start end] :as n} notes
          :let [start (snap start)]]
      (assoc n :start start :end (max (+ start step) (snap end))))))

(def ^:private together
  "Notes that start within this many frames of each other are a chord:
  nobody's fingers land at exactly the same moment."
  3)

(defn- one-voice
  "One note at a time: the highest of each chord, each ending by the time the
  next starts. Takes and gives frames. Returns {:notes, :chords (their starts)}."
  [notes]
  (let [groups (reduce (fn [groups n]
                         (if (and (seq groups) (<= (- (:start n) (:start (first (peek groups)))) together))
                           (conj (pop groups) (conj (peek groups) n))
                           (conj groups [n])))
                       [] (sort-by :start notes))
        tops (mapv #(assoc (apply max-key :pitch %) :start (:start (first %))) groups)]
    {:chords (mapv :start (map first (filter next groups)))
     :notes (vec (for [[{:keys [pitch start end] :as n} following] (partition-all 2 1 tops)
                       :let [end (max (inc start) (if following (min end (:start following)) end))
                             ;; the same note again straight after would sound like one long one
                             again? (and following (= pitch (:pitch following)) (< (- (:start following) end) 2))]]
                   (assoc n :end (if again? (max (inc start) (- (:start following) 2)) end))))}))

(def ^:private lowest "A0: the triangle channel can't go lower." 21)

(defn- note-name [pitch]
  (keyword (str (["c" "cs" "d" "ds" "e" "f" "fs" "g" "gs" "a" "as" "b"] (mod pitch 12)) (dec (quot pitch 12)))))

(defn- lasting
  "[[note frames] ...] for a note of any length: 255 frames is the most one can have."
  [note frames]
  (when (pos? frames)
    (concat (repeat (quot frames 255) [note 255])
            (when (pos? (mod frames 255)) [[note (mod frames 255)]]))))

(defn- track-label [{:keys [name channel]}]
  (if (str/blank? name) (str "channel " channel) (str "\"" name "\"")))

(defn- choose
  "The track to play: number or name `part` if there is one, or else the first that isn't drums."
  [tracks part]
  (let [listed (str/join ", " (map-indexed (fn [i t] (str (inc i) " " (track-label t) (when (:drums? t) " (drums)"))) tracks))]
    (cond
      (empty? tracks) (throw (ex-info "There are no notes in it" {}))
      part (or (if (number? part)
                 (get tracks (dec part))
                 (first (filter #(= (str/lower-case part) (str/lower-case (or (:name %) ""))) tracks)))
               (throw (ex-info (str "It has no track " (pr-str part) ". It has: " listed) {:part part})))
      :else (or (first (remove :drums? tracks))
                (throw (ex-info "It only has drums, and there's nothing to play those on yet" {}))))))

(defn tune
  "The tune in a MIDI file (see `read-file`). Options:

    :part       the track to play, by its name or its number (from 1);
                default: the first that isn't drums
    :quantize   put the notes on the beat: 16 for the nearest sixteenth
                note, 8 for eighths, 12 for triplets. Default: as played
    :transpose  move it up (or down, if negative) this many semitones

  Returns {:notes (for cartridj.sound/song), :report (lines of text)}."
  [{:keys [ticks-per-beat signature tempos tracks] :as midi} {:keys [part quantize transpose]}]
  (let [track (choose tracks part)
        played (cond-> (:notes track) quantize (on-grid midi quantize))
        bar (/ (* 4 ticks-per-beat (:beats signature)) (:unit signature))
        ;; the loop is whole bars. A last note let go of a little late doesn't make another bar
        slack (/ ticks-per-beat 4)
        first-bar (long (quot (apply min (map :start played)) bar))
        last-start (apply max (map :start played))
        last-bar (long (max (inc (quot last-start bar))
                            (Math/ceil (double (/ (- (apply max (map :end played)) slack) bar)))))
        frame (frame-at midi)
        from (frame (* bar first-bar))
        total (- (frame (* bar last-bar)) from)
        in-frames (for [n played] (-> n (update :start #(- (frame %) from)) (update :end #(- (frame %) from))))
        {:keys [notes chords]} (one-voice in-frames)
        pitched (for [n notes]
                  (let [p (+ (:pitch n) (or transpose 0))]
                    (assoc n :pitch (if (< p lowest) (+ p (* 12 (long (Math/ceil (/ (- lowest p) 12.0))))) p)
                           :moved? (< p lowest))))
        ;; where in the tune a frame is, to tell someone: "bar 3"
        bar-of (fn [f] (inc (count (take-while #(<= (- (frame (* bar %)) from) f) (range (inc first-bar) last-bar)))))
        bars-of (fn [frames] (str/join ", " (distinct (map bar-of frames))))
        steps (loop [at 0, ns pitched, out []]
                (if-let [{:keys [pitch start end]} (first ns)]
                  (let [end (min end total)]
                    (recur end (rest ns) (-> out (into (lasting :rest (- start at))) (into (lasting (note-name pitch) (- end start))))))
                  (into out (lasting :rest (- total at)))))
        others (remove #(identical? track %) tracks)
        count-of (fn [n thing] (str n " " thing (when-not (= 1 n) "s")))]
    {:notes (vec steps)
     :report
     (remove nil?
             [(format "%s, %s, %.1f seconds, %d/%d at %.0f beats a minute%s"
                      (count-of (count pitched) "note") (count-of (- last-bar first-bar) "bar") (/ total frames-per-second)
                      (:beats signature) (:unit signature) (/ 6e7 (:us-per-beat (first tempos)))
                      (if (next tempos) " to start with" ""))
              (when (pos? first-bar) (str "Left out " (count-of first-bar "empty bar") " at the start."))
              (when (seq chords)
                (str (count-of (count chords) "chord") " (in bar " (bars-of chords) "): an NES channel plays one note at a time, so only the highest was kept."))
              (when-let [low (seq (filter :moved? pitched))]
                (str (count-of (count low) "note") " too low for the triangle channel (in bar " (bars-of (map :start low)) "): moved up an octave."))
              (when (seq others)
                (str "Playing the track " (track-label track) ". Not played: " (str/join ", " (map track-label others))
                     ". The game has one channel of music so far; :part picks another track."))])}))
