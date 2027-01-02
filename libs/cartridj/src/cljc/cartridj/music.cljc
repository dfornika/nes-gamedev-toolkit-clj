(ns cartridj.music
  "Songs in up to four parts: two pulse channels, the triangle, and drums
  on the noise channel.

  A song is a map. Time is counted in steps, a few to each beat:

    {:tempo 120                       ; beats a minute
     :steps 4                         ; steps in a beat (default 4: sixteenth notes)
     :instruments
     {:lead  {:duty 1 :volume [12 10 9 8] :end [4 2]}
      :bass  {}
      :kick  {:drum [[12 15] [14 9] [15 4]]}
      :hat   {:drum [[2 6] [2 2]]}}
     :patterns
     {:verse {:pulse1   [:lead [:e4 2] [:g4 2] [:a4 3] [:rest 1]]
              :triangle [:bass [:a2 4] [:e2 4]]
              :noise    [[:kick 2] [:hat 2] [:kick 2] [:hat 2]]}
      :chorus {...}}
     :order [:verse :verse :chorus]
     :loop 1}                         ; go back to here in the :order (default 0: the start).
                                      ; false to play it once, and stop

  Give the runtime some as its :songs, and start one with
  (rt/play-song :theme): see cartridj.runtime.

  A part is a list of notes, [:e4 2] being the E above middle C for 2 steps,
  and [:rest 2] letting go for 2. A keyword by itself is the instrument for the
  notes after it. On the noise channel the notes are drums, each of which is
  an instrument: [:kick 2] hits it, and the next is 2 steps later. A drum
  rings for as long as it's written to, however soon a rest comes.

  The parts of a pattern have to be the same length. One that's left out is
  silent. What's used twice is kept in the ROM once, so repeats are cheap.

  An instrument says what each note does, a frame (a 60th of a second) at a time:

    :volume  0 to 15 in each frame, staying at the last of them until the
             note's let go (default [15])
    :end     the same, for after it's let go, and then silence (default: silence at once)
    :duty    0 to 3, the tone, on the pulse channels (see cartridj.sound)
    :drum    for the noise channel, in place of those: [pitch volume] in each
             frame, and then silence. Pitch 0 is a high hiss, 15 a low rumble

  The triangle has no volume: 0 is off, and anything else on. So to hear a
  note played twice there, end it early: a :volume of [1 1 1 1 1 1 0], say, or a rest.

  The player (`step`) runs in the main loop, once a frame. Each time, it
  moves every note on by a frame, and now and then it's time for a step. (It
  adds up fractions of a step, so any tempo comes out right over time, and
  nothing's more than a frame out.) If the game missed a frame it plays two,
  to keep the beat.

  Sound effects (see cartridj.sound) borrow a channel from the music:

    (play-effect {:channel :pulse1 :hz 220 :decay 3})

  The music carries on underneath, unheard on that channel, and when the
  effect's over its note comes back, as far along as it would have been. Don't use
  cartridj.sound/play with a song in parts: the player would write over the effect.

  A game whose songs are all plain lists of notes (cartridj.sound/song)
  doesn't use any of this: the runtime has a smaller player for those. Next to a
  song in parts, a list is played by this one, and sounds the same."
  (:require [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]
            [cartridj.sound :as sound]))

(def parts
  "The channels, in the order the sound chip has them."
  [:pulse1 :pulse2 :triangle :noise])

(defn- fail [message data]
  (throw (ex-info message data)))

;; ---------------------------------------------------------------------------
;; A song as data
;;
;; What the player reads:
;;
;;   a song      how much of a step a frame is, less 1 (in 65536ths); its patterns'
;;               addresses in order; 0; and the address in that list to go back to (or 0)
;;   a pattern   how many steps, then its four parts' addresses
;;   a part      $00-$5F  play this note (or drum)
;;               $60      let go         $61  carry on as you were
;;               $80-$DF  the notes after this last 1 to 96 steps
;;               $E0-$FF  the notes after this are in this voice
;;   a voice     where its end starts; a byte for the channel's first register for
;;               each frame; 0 (stay there); the same for its end; 0. (A drum has two
;;               bytes a frame, the second being its pitch, and no end.)
;;   the pitches a table of the timer's low bytes, and one of its high

(def ^:private let-go 0x60)
(def ^:private carry-on 0x61)
(def ^:private longest "What one byte can say, in steps." 96)
(def ^:private most-voices "...and how many voices. One is silence." 32)

(def ^:private frames-per-second 60.0988)

(defn rate
  "How much of a step goes by in a frame, in 65536ths."
  [{:keys [tempo steps] :or {steps 4}}]
  (when-not (and (number? tempo) (pos? tempo) (number? steps) (pos? steps))
    (fail (str "A song needs a :tempo in beats a minute (and :steps in a beat), not " (pr-str tempo) " and " (pr-str steps)) {}))
  (let [r (Math/round (double (/ (* 65536 tempo steps) (* 60 frames-per-second))))]
    (when-not (<= 1 r 65536)
      (fail (str "A :tempo of " tempo " with " steps " :steps in a beat is more than a step a frame") {:tempo tempo :steps steps}))
    r))

(def ^:private lowest "A1 on a pulse channel, and A0 on the triangle, are as low as they go: number 33 to MIDI." 33)

(defn- hz [midi] (* 440.0 (Math/pow 2.0 (/ (- midi 69) 12.0))))

(defn- pitch
  "The number of a note's timer value, counting up in semitones from `lowest`. With
  the same value the triangle plays an octave lower, so its notes are an octave up."
  [part note]
  (let [midi (+ 69 (Math/round (* 12 (/ (Math/log (/ (sound/note-hz note) 440.0)) (Math/log 2.0)))))
        n (- (+ midi (if (= part :triangle) 12 0)) lowest)]
    (when-not (< -1 n let-go)
      (fail (str "The note " note " is out of reach for " part ", whose lowest is " (if (= part :triangle) :a0 :a1)) {:note note :part part}))
    n))

(defn- volumes [instrument k default]
  (let [vs (get instrument k default)]
    (when-not (and (sequential? vs) (seq vs) (every? #(and (int? %) (<= 0 % 15)) vs))
      (fail (str "An instrument's " k " is a list of volumes from 0 to 15, one for each frame, not " (pr-str vs)) {:instrument instrument}))
    vs))

(defn- voice
  "An instrument as the bytes the player reads (see above), for a part."
  [part {:keys [duty drum] :or {duty 2} :as instrument}]
  (let [level (fn [v]
                (case part
                  :triangle (if (pos? v) 0xFF 0x80)                ; (a count that never runs out, or none)
                  :noise (bit-or 0x30 v)
                  (bit-or (bit-shift-left duty 6) 0x30 v)))        ; $30: no fading or ending by itself
        bytes (if (= part :noise)
                (do (when-not (and (sequential? drum) (seq drum)
                                   (every? (fn [[p v :as hit]] (and (= 2 (count hit)) (int? p) (<= 0 p 15) (int? v) (<= 0 v 15))) drum))
                      (fail (str "The noise channel plays drums: {:drum [[pitch volume] ...]}, both 0 to 15, not " (pr-str instrument))
                            {:instrument instrument}))
                    (concat [1] (mapcat (fn [[p v]] [(level v) p]) drum) [(level 0) 0 0]))
                (let [_ (when drum (fail (str "A :drum is for the noise channel, not " part) {:instrument instrument}))
                      _ (when-not (contains? #{0 1 2 3} duty) (fail (str "An instrument's :duty is 0 to 3, not " (pr-str duty)) {:instrument instrument}))
                      start (volumes instrument :volume [15])
                      end (volumes instrument :end [0])]
                  (concat [(+ 2 (count start))]
                          (map level start) [0]
                          (map level end) (when (pos? (last end)) [(level 0)]) [0])))]
    (when (> (count bytes) 255)
      (fail "An instrument's volumes are too long: 250 frames or so at most (half that for a drum)" {:instrument instrument}))
    (vec bytes)))

(def ^:private silence "The voice that every part starts in, number 0." [1 0])

(defn- plain
  "A plain list of notes as a song in parts: a step is a frame."
  [notes]
  {:rate 65536
   :instruments {:plain {}}
   :patterns {:all {:triangle (into [:plain] notes)}}
   :order [:all]})

(defn- read-part
  "A part's notes as [[:play pitch-or-voice steps voice] or [:rest steps] ...], rests together."
  [instruments part events]
  (let [instrument (fn [k] (or (get instruments k)
                               (fail (str "There's no instrument " k ". There are " (vec (keys instruments))) {:instrument k})))]
    (loop [[event & more :as events] (seq events), now nil, out []]
      (cond
        (empty? events) out
        (keyword? event) (do (when (= part :noise)
                               (fail (str "On the noise channel every note is a drum, like [" event " 2]") {:event event}))
                             (recur more (voice part (instrument event)) out))
        :else
        (let [[note steps] (if (sequential? event) event [nil nil])]
          (when-not (and (keyword? note) (int? steps) (pos? steps) (= 2 (count event)))
            (fail (str "A note is like [:e4 2], a name and how many steps, not " (pr-str event)) {:event event}))
          (recur more now
                 (cond
                   (not= :rest note) (conj out (if (= part :noise)
                                                 [:play nil steps (voice part (instrument note))]
                                                 [:play (pitch part note) steps
                                                  (or now (fail (str "What plays " (pr-str event) "? Put an instrument before it, in " part) {:event event}))]))
                   (= :rest (first (peek out))) (conj (pop out) [:rest (+ steps (second (peek out)))])
                   :else (conj out [:rest steps]))))))))

(defn- steps-in [notes]
  (reduce + (for [[what a steps] notes] (if (= what :rest) a steps))))

(defn- read-pattern [instruments pattern-name pattern]
  (when-let [other (first (remove (set parts) (keys pattern)))]
    (fail (str "The parts of a pattern are " parts ", not " (pr-str other)) {:pattern pattern-name}))
  (let [notes (into {} (for [[part events] pattern] [part (read-part instruments part events)]))
        lengths (into {} (for [[part ns] notes] [part (steps-in ns)]))
        steps (or (first (vals lengths)) 0)]
    (when-not (apply = steps (vals lengths))
      (fail (str "The parts of the pattern " pattern-name " aren't the same length. In steps: " (pr-str lengths)) {:pattern pattern-name}))
    (when-not (<= 1 steps 65535)
      (fail (str "The pattern " pattern-name " has nothing in it") {:pattern pattern-name}))
    {:steps steps
     :parts (mapv #(get notes % [[:rest steps]]) parts)}))

(defn- read-song
  "A song's patterns, in the order they're played, and where it loops."
  [song]
  (let [{:keys [instruments patterns order] back :loop :or {back 0} :as song} (if (map? song) song (plain song))
        read (into {} (for [[k p] patterns] [k (read-pattern instruments k p)]))]
    (when-not (seq order)
      (fail "A song needs an :order: which of its :patterns to play, as a list" {}))
    (when-not (or (false? back) (and (int? back) (< -1 back (count order))))
      (fail (str "A song's :loop is a place in its :order, from 0 to " (dec (count order)) ", or false, not " (pr-str back)) {:loop back}))
    {:rate (or (:rate song) (rate song))
     :loop back
     :patterns (mapv #(or (read %) (fail (str "There's no pattern " (pr-str %) ". There are " (vec (keys patterns))) {:pattern %})) order)}))

(defn- part-bytes
  "A part as the bytes the player reads. `number` gives a voice's number."
  [number lowest-pitch notes]
  (loop [[[what a b c] & more :as notes] (seq notes), length nil, sounding nil, out []]
    (if (empty? notes)
      out
      (let [rest? (= what :rest)
            drum? (and (not rest?) (nil? a))
            steps (if rest? a b)
            now (if (or rest? drum?) sounding (number c))
            first-steps (min steps longest)
            note (cond rest? let-go drum? (number c) :else (- a lowest-pitch))
            ;; what one byte can't say: whole lots of `longest`, and what's left
            lengths (cons first-steps (loop [left (- steps first-steps), ls []]
                                        (if (pos? left) (recur (- left (min left longest)) (conj ls (min left longest))) ls)))
            [out length] (reduce (fn [[out length] [n steps]]
                                   [(cond-> out (not= steps length) (conj (+ 0x7F steps)) true (conj n)) steps])
                                 [(cond-> out (not= now sounding) (conj (+ 0xE0 now))) length]
                                 (map vector (cons note (repeat carry-on)) lengths))]
        (recur more length now out)))))

(defn in-parts?
  "Do these songs ({name song}) need this player? If they're all plain lists of notes, no."
  [songs]
  (boolean (some map? (vals songs))))

(defn song-label [song-name] (keyword "song" (name song-name)))

(defn data
  "All a game's songs, {name song}, as assembler forms: each under its label
  (:song/theme), with the voices, pitches, parts and patterns they share."
  [songs]
  (let [songs (into [] (for [[song-name song] songs] [song-name (read-song song)]))
        notes (for [[_ song] songs, pattern (:patterns song), part (:parts pattern), note part :when (= :play (first note))] note)
        pitches (keep second notes)
        [low high] (if (seq pitches) [(apply min pitches) (apply max pitches)] [0 0])
        tones (distinct (for [[_ pitch _ v] notes :when pitch] v))
        drums (distinct (for [[_ pitch _ v] notes :when (nil? pitch)] v))
        _ (when (>= (count tones) most-voices)
            (fail (str "The songs have " (count tones) " different instruments between them. There's room for " (dec most-voices)) {}))
        voices (vec (distinct (concat [silence] tones drums)))
        _ (when (> (count voices) let-go)
            (fail (str "The songs have " (count voices) " different instruments and drums between them. There's room for " (dec let-go)) {}))
        number (into {} (map-indexed (fn [i v] [v i]) voices))
        patterns (vec (distinct (mapcat (comp :patterns second) songs)))
        as-bytes #(part-bytes number low %)
        streams (vec (distinct (mapcat #(map as-bytes (:parts %)) patterns)))
        numbered (fn [what things] (into {} (map-indexed (fn [i x] [x (keyword what (str i))]) things)))
        stream-label (numbered "music-part" streams)
        pattern-label (numbered "music-pattern" patterns)
        voice-label (numbered "music-voice" voices)
        periods (map #(sound/period (hz (+ lowest %))) (range low (inc high)))]
    [[:label :music-periods/lo] [:db (map #(bit-and % 0xFF) periods)]
     [:label :music-periods/hi] [:db (map #(bit-shift-right % 8) periods)]
     [:label :music-voices] (into [:dw] (map voice-label voices))
     (for [v voices] [[:label (voice-label v)] [:db v]])
     (for [s streams] [[:label (stream-label s)] [:db s]])
     (for [p patterns] [[:label (pattern-label p)] (into [:dw (:steps p)] (map (comp stream-label as-bytes) (:parts p)))])
     (for [[song-name {:keys [rate patterns] back :loop}] songs
           :let [loop-label (keyword "song-loop" (name song-name))]]
       [[:label (song-label song-name)]
        [:dw (dec rate)]
        (for [[i p] (map-indexed vector patterns)]
          [(when (= i back) [:label loop-label])
           [:dw (pattern-label p)]])
        [:dw 0 (if back loop-label 0)]])]))

;; ---------------------------------------------------------------------------
;; The player

(def variables
  "What the player remembers. The first four are the ones that the runtime's
  play-song and stop-music set, whichever player a game has."
  [[:music [[:at :u16]                   ; a pointer, for whatever's being read
            [:start :u16]                ; the song
            [:wait :u8]                  ; 1: start it from its beginning
            [:on :bool]
            [:sounding :bool]            ; (so there's something to silence when it stops)
            [:order :u16]                ; the place in the song's list of patterns
            [:left :u16]                 ; steps left in this pattern
            [:rate :u16]                 ; how much of a step a frame is, less 1
            [:part-step :u16]            ; how far through a step it is
            [:frame :u8]                 ; :rt/frame, when it last played
            [:behind :u8]]]              ; frames still to play
   [:music-part {:pulse1 :u16 :pulse2 :u16 :triangle :u16 :noise :u16}]   ; the place in each part
   [:music-note [:soa 4 {:wait :u8       ; steps until the next one
                         :length :u8     ; how many steps the next ones last
                         :voice :u8
                         :place :u8      ; how far into the voice it is
                         :level :u8      ; what its first register should be now
                         :pitch :u8      ; ...and the note's pitch, or the drum's
                         :lent :u8}]]])  ; frames until it's back from a sound effect

(def ^:private most-behind
  "If the game misses more frames than this, the tune waits instead."
  3)

(def ^:private silence-all
  (sub/sub
   :music-silence
   "Silence the channels, but for any that are lent to a sound effect. Uses A, X and Y."
   [[:ldx [:imm 3]]
    (gen/do-while :positive
                  [:lda [:imm 0x30]]
                  [:cpx [:imm 2]]
                  (gen/when-flag :equal [:lda [:imm 0x80]])
                  [:sta :music-note/level :x]
                  [:pha] [:txa] [:asl :a] [:asl :a] [:tay] [:pla]
                  [:pha] [:lda :music-note/lent :x] [:cmp [:imm 1]] [:pla]
                  (gen/when-flag :no-carry [:sta :pulse1 :y])
                  [:dex])]))

(def ^:private sound-note
  (let [drum (asm/genlabel "drum")
        done (asm/genlabel "sounded")]
    (sub/sub
     :music-sound-note
     "Give part X's pitch to its channel, which starts the wave again. Uses A and Y."
     [[:cpx [:imm 3]] [:beq drum]
      [:ldy :music-note/pitch :x]
      [:lda :music-periods/hi :y] [:pha]
      [:lda :music-periods/lo :y] [:pha]
      [:txa] [:asl :a] [:asl :a] [:tay]              ; (its registers)
      [:pla] [:sta [:+ :pulse1 2] :y]
      [:lda [:imm 0x08]] [:sta [:+ :pulse1 1] :y]    ; no sweep (and 8, or it would mute the low notes)
      [:pla] [:sta [:+ :pulse1 3] :y]
      [:jmp done]
      [:label drum]
      [:lda [:imm 0x08]] [:sta [:+ :noise 3]]
      [:label done]])))

(def ^:private start-song
  (sub/sub
   :music-start
   "Start the song at :music/start from its beginning. Uses A, X and Y."
   [(call silence-all)
    (gen/move :music/wait [:imm 0])
    (gen/move :music/sounding [:imm 1])
    (gen/move16 :music/at :music/start)
    [:ldy [:imm 0]]
    [:lda [:ind :music/at] :y] [:sta :music/rate] [:iny]
    [:lda [:ind :music/at] :y] [:sta [:+ :music/rate 1]]
    (gen/move16 :music/order :music/start)
    (gen/add16 :music/order [:imm 2])
    (gen/move16 :music/left [:imm 0])
    (gen/move16 :music/part-step [:imm 0xFFFF])    ; the first step is right away
    (gen/move :music/behind [:imm 1])
    [:ldx [:imm 3]]
    (gen/do-while :positive
                  [:lda [:imm 0]] [:sta :music-note/voice :x] [:sta :music-note/pitch :x]
                  [:lda [:imm 1]] [:sta :music-note/place :x]
                  [:dex])]))

(def ^:private next-pattern
  (let [again (asm/genlabel "next-in-order")
        found (asm/genlabel "pattern")
        done (asm/genlabel "started")]
    (sub/sub
     :music-next-pattern
     "Start the next pattern in the song's order, going back if it's at the
  end of it, or stopping if there's nowhere to go back to. Uses A, X and Y."
     [[:label again]
      (gen/move16 :music/at :music/order)
      [:ldy [:imm 0]]
      [:lda [:ind :music/at] :y] [:sta :rt/temp] [:iny]
      [:lda [:ind :music/at] :y]                     ; (nothing in the ROM has a high byte of 0)
      [:bne found]
      [:iny] [:lda [:ind :music/at] :y] [:sta :music/order]
      [:iny] [:lda [:ind :music/at] :y] [:sta [:+ :music/order 1]]
      [:bne again]
      [:sta :music/on]                               ; (A is 0)
      [:jmp done]
      [:label found]
      [:sta [:+ :music/at 1]]
      [:lda :rt/temp] [:sta :music/at]
      (gen/add16 :music/order [:imm 2])
      [:ldy [:imm 0]]
      [:lda [:ind :music/at] :y] [:sta :music/left] [:iny]
      [:lda [:ind :music/at] :y] [:sta [:+ :music/left 1]] [:iny]
      [:ldx [:imm 0]]
      (gen/do-while :not-equal
                    [:lda [:ind :music/at] :y] [:sta :music-part/pulse1 :x]
                    [:iny] [:inx] [:cpx [:imm 8]])
      [:lda [:imm 1]]
      (for [i (range 4)] [:sta [:+ :music-note/wait i]])
      [:label done]])))

(def ^:private next-note
  (let [again (asm/genlabel "read")
        voice (asm/genlabel "voice")
        note (asm/genlabel "note")
        drum (asm/genlabel "drum")
        start (asm/genlabel "start")
        rest (asm/genlabel "rest")
        done (asm/genlabel "read-note")]
    (sub/sub
     :music-next-note
     "Read the next note of part X (0 to 3), and start it: its pitch, and its
  voice from the beginning. Uses A and Y."
     [[:txa] [:asl :a] [:tay] [:sty :rt/temp2]
      [:lda :music-part/pulse1 :y] [:sta :music/at]
      [:lda [:+ :music-part/pulse1 1] :y] [:sta [:+ :music/at 1]]
      [:ldy [:imm 0]]

      [:label again]
      [:lda [:ind :music/at] :y] [:iny]
      [:cmp [:imm 0x80]] [:bcc note]
      [:cmp [:imm 0xE0]] [:bcs voice]
      [:sbc [:imm 0x7E]]                             ; (the carry's clear, so that's less $7F)
      [:sta :music-note/length :x]
      [:jmp again]
      [:label voice]
      [:and [:imm 0x1F]] [:sta :music-note/voice :x]
      [:jmp again]

      [:label note]
      [:sta :rt/temp]
      ;; where this part is up to now
      [:tya] [:ldy :rt/temp2]
      [:clc] [:adc :music/at] [:sta :music-part/pulse1 :y]
      [:lda [:+ :music/at 1]] [:adc [:imm 0]] [:sta [:+ :music-part/pulse1 1] :y]
      [:lda :music-note/length :x] [:sta :music-note/wait :x]

      [:lda :rt/temp]
      [:cmp [:imm let-go]]
      [:beq rest]
      [:bcs done]                                    ; carry on
      [:cpx [:imm 3]] [:beq drum]

      [:sta :music-note/pitch :x]
      [:jmp start]
      [:label drum]                                  ; the note is its voice
      [:sta :music-note/voice :x]
      [:label start]
      [:lda [:imm 1]] [:sta :music-note/place :x]
      [:lda :music-note/lent :x]
      (gen/when-flag :zero (call sound-note))
      [:jmp done]

      [:label rest]                                  ; to the voice's end, if it's not there already
      [:cpx [:imm 3]] [:beq done]
      [:lda :music-note/voice :x] [:asl :a] [:tay]
      [:lda :music-voices :y] [:sta :music/at]
      [:lda [:+ :music-voices 1] :y] [:sta [:+ :music/at 1]]
      [:ldy [:imm 0]] [:lda [:ind :music/at] :y]
      [:cmp :music-note/place :x]
      [:bcc done]
      [:sta :music-note/place :x]
      [:label done]])))

(def ^:private play-frame
  (let [stays (asm/genlabel "stays")
        lent (asm/genlabel "lent")
        ours (asm/genlabel "ours")
        each (asm/genlabel "each-voice")
        tone (asm/genlabel "tone")
        done (asm/genlabel "stopped")]
    (sub/sub
     :music-frame
     "A frame of the song: a step, if it's time for one, and then each
  channel's volume. A channel that's lent out is left alone until its
  time's up, and then it gets its note back too. Uses A, X and Y."
     [[:sec]                                         ; (the 1 that the rate is less by)
      [:lda :music/part-step] [:adc :music/rate] [:sta :music/part-step]
      [:lda [:+ :music/part-step 1]] [:adc [:+ :music/rate 1]] [:sta [:+ :music/part-step 1]]
      (gen/when-flag :carry
                     [:lda :music/left] [:ora [:+ :music/left 1]]
                     (gen/when-flag :zero
                                    (call next-pattern)
                                    [:lda :music/on]
                                    [:beq done])
                     (gen/dec16 :music/left)
                     [:ldx [:imm 3]]
                     (gen/do-while :positive
                                   [:dec :music-note/wait :x]
                                   (gen/when-flag :zero (call next-note))
                                   [:dex]))
      [:ldx [:imm 3]]
      [:label each]
      [:lda :music-note/voice :x] [:asl :a] [:tay]
      [:lda :music-voices :y] [:sta :music/at]
      [:lda [:+ :music-voices 1] :y] [:sta [:+ :music/at 1]]
      [:ldy :music-note/place :x]
      [:lda [:ind :music/at] :y]
      [:beq stays]
      [:sta :music-note/level :x]
      [:iny]
      [:cpx [:imm 3]] [:bne tone]
      [:lda [:ind :music/at] :y] [:sta :music-note/pitch :x]
      [:iny]
      [:label tone]
      [:tya] [:sta :music-note/place :x]
      [:label stays]
      [:lda :music-note/lent :x]
      [:beq ours]
      [:dec :music-note/lent :x]
      [:bne lent]
      (call sound-note)
      [:label ours]
      [:txa] [:asl :a] [:asl :a] [:tay]
      [:lda :music-note/level :x] [:sta :pulse1 :y]
      [:cpx [:imm 3]]
      (gen/when-flag :equal (gen/move [:+ :noise 2] [:+ :music-note/pitch 3]))
      [:label lent]
      [:dex]
      [:bpl each]
      [:label done]])))

(def ^:private count-effects
  (sub/sub
   :music-count-effects
   "With no song playing, count down the channels lent to effects, which
  end by themselves. Uses A and X."
   [[:ldx [:imm 3]]
    (gen/do-while :positive
                  [:lda :music-note/lent :x]
                  (gen/when-flag :not-zero [:dec :music-note/lent :x])
                  [:dex])]))

(def step
  "Subroutine: play the song, if there is one, up to this frame. The runtime
  calls it at the top of its main loop. Uses A, X and Y."
  (let [done (asm/genlabel "played")
        playing (asm/genlabel "playing")
        again (asm/genlabel "catch-up")]
    (sub/sub
     :music-step
     "Play the song, if there is one: a frame of it for every frame since the last time."
     [[:lda :rt/frame] [:sec] [:sbc :music/frame]
      [:beq done]
      [:cmp [:imm (inc most-behind)]]
      (gen/when-flag :carry [:lda [:imm most-behind]])
      [:sta :music/behind]
      (gen/move :music/frame :rt/frame)
      [:lda :music/on]
      [:bne playing]
      [:lda :music/sounding]                         ; it's just been stopped
      (gen/when-flag :not-zero
                     (gen/move :music/sounding [:imm 0])
                     (call silence-all))
      (call count-effects)
      [:jmp done]

      [:label playing]
      [:lda :music/wait]
      (gen/when-flag :not-zero (call start-song))
      [:label again]
      (call play-frame)
      [:lda :music/on] [:beq done]                   ; that was the end
      [:dec :music/behind]
      [:bne again]
      [:label done]])))

(defn play-effect
  "Start a sound effect (see cartridj.sound/registers) in a game with a song in parts,
  whether or not one's playing. It borrows its channel from the music until it's over, or
  until another effect on the same channel cuts it off. Uses A."
  [{:keys [channel] :as effect}]
  [(sound/play effect)
   [:lda [:imm (sound/frames effect)]]
   [:sta [:+ :music-note/lent (.indexOf parts channel)]]])
