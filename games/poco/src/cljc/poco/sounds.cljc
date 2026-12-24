(ns poco.sounds
  "What Poco sounds like: every sound effect, and what it's made of.

  Change a number, build, and listen (the Sound tab in NES.cljs shows what
  each channel is doing). What the keys mean is in cartridj.sound/registers.
  The ones to try first:

    :hz      the pitch (a noise has a :pitch instead: 0 a hiss, 15 a rumble)
    :decay   how slowly it fades: 0 is a click, 15 about a second
    :duty    the tone: 0 thin and reedy, 1 fuller, 2 round
    :sweep   slides the pitch, in steps: a big :period makes the steps slow
             enough to hear as separate notes. A :shift of 2 goes up a
             fourth a step, 3 a bit more than a tone, 7 hardly at all

  A new sound cuts off the one before it on the same channel, so sounds
  that happen together are on different ones: the player's voice and
  troubles on :pulse1, good things on :pulse2, hits and thumps on :noise.
  The triangle is free, for music.

  Where they're played is in poco.core: look for `(play-sound :coin)`."
  (:require [cartridj.sound :as sound]
            [zeropage.sub :as sub :refer [call]]))

(def effects
  {;; the stick, and the sword's longer swish. Hitting something cuts it off
   :swing  {:channel :noise :pitch 3 :decay 1}
   :slash  {:channel :noise :pitch 5 :decay 3}
   :hit    {:channel :noise :pitch 10 :decay 2}
   :boom   {:channel :noise :pitch 13 :decay 8}
   ;; the player
   :hurt   {:channel :pulse1 :hz 440 :duty 1 :decay 4
            :sweep {:period 1 :shift 3}}                 ; falls away
   :over   {:channel :pulse1 :hz 523 :duty 2 :decay 14
            :sweep {:period 7 :shift 3}}                 ; steps slowly down
   :jump   {:channel :pulse1 :hz 220 :duty 2 :decay 3
            :sweep {:period 2 :shift 3 :up? true}}
   ;; good things
   :coin   {:channel :pulse2 :hz 988 :duty 2 :decay 3
            :sweep {:period 7 :shift 2 :up? true}}       ; a quick run up in fourths
   :item   {:channel :pulse2 :hz 392 :duty 2 :decay 6
            :sweep {:period 7 :shift 2 :up? true}}       ; the same, lower and longer
   :eat    {:channel :pulse2 :hz 523 :duty 1 :decay 4
            :sweep {:period 7 :shift 3 :up? true}}
   ;; talking, shops and the items screen
   :letter {:channel :pulse1 :hz 587 :duty 1 :volume 3 :length 5}
   :cursor {:channel :pulse1 :hz 880 :duty 1 :volume 4 :length 5}
   :no     {:channel :pulse1 :hz 110 :duty 1 :volume 7 :length 2}
   :door   {:channel :noise :pitch 14 :decay 2}})

(def ^:private subroutines
  (into {}
        (for [[id effect] effects]
          [id (sub/sub (keyword (str "sound-" (name id)))
                       (str "The sound " id " (see poco.sounds). Changes only A.")
                       (sound/play effect))])))

(defn play-sound
  "Start the sound effect `id` (one of `effects`). Changes only A."
  [id]
  (call (or (subroutines id)
            (throw (ex-info (str "There's no sound " id ": poco.sounds has " (vec (keys effects))) {:sound id})))))
