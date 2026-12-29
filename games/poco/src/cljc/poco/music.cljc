(ns poco.music
  "The game's music: a tune for each place, made from MIDI files.

  Put a MIDI file in resources/assets/music, named for where it plays
  (`places`: town.mid, cave.mid, title.mid), and run

    clojure -T:build music

  which writes resources/assets/songs.edn (see asset-tools.midi), what the game
  is built from. A place with no tune is quiet.

  A tune starts when the player arrives in its place, goes round and round,
  and carries on from screen to screen, through talking and the items screen."
  (:require [cartridj.runtime :as rt]
            [poco.util :as util]
            [zeropage.asm :as asm]
            [zeropage.gen :as gen]))

(def places
  "Where there can be music, and the state of the game that starts it. In
  the order they're numbered in the variable :tune (from 1)."
  [[:title :title] [:town :screen] [:cave :cave]])

(def songs
  "The tunes: a map from a place to its notes (see cartridj.sound/song)."
  (util/inline-edn-resource "assets/songs.edn"))

(def variables
  "The variable the music needs, if there's any."
  [[:tune [:enum (into {0 :none} (map-indexed (fn [i [place _]] [(inc i) place]) places))]
    {:doc "Whose tune was started last (it's not started again until the place changes)"}]])

(defn- arrive
  "Start the tune of place number `n`, or stop the music if it hasn't one,
  unless that's been done already."
  [songs n place]
  (let [done (asm/genlabel "tuned")]
    [[:lda :tune]
     [:cmp [:imm n]]
     [:beq done]
     (gen/move :tune [:imm n])
     (if (songs place) (rt/play-song place) (rt/stop-music))
     [:label done]]))

(defn with-music
  "The game's `states` ([[name state] ...]), with `songs` in them."
  [states songs]
  (let [numbered (into {} (map-indexed (fn [i [place state]] [state [(inc i) place]]) places))]
    (vec (for [[state-name state] states
               :let [[n place] (numbered state-name)]]
           [state-name (cond-> state n (update :enter #(vector (arrive songs n place) %)))]))))
