(ns poco.story
  "What people say, when it depends on what's happened: who has asked for what, what the player's
  carrying, and what comes of it.

  The game remembers `facts`: things that have happened, a bit each in the variable :story. Someone in a
  screen (an :npc in poco.world) with just one thing to say has :says. Someone with more has :talks, a
  list, and says the first one that fits:

    :talks [{:has :milk, :not-done :brought-milk     ; when it fits
             :says [\"THANK YOU!\"]
             :takes :milk, :does :brought-milk, :heart true}   ; what comes of it
            {:says [\"HELLO.\"]}]                      ; the last one always fits

  :has is an item the player has to have; :done and :not-done are a fact, or a
  set of them. Then :takes is an item they lose, :does a fact (or a set) that's so from now on, and
  :heart true gives them room for one more heart, and fills them all.

  In the ROM it's one table of every talk there is (`tables`), read by poco.core/talk-to: a
  person's are next to each other, and `first-talk` is where they start."
  (:require [poco.menu :as menu]
            [poco.talk :as talk]
            [poco.world :as world]))

(def facts
  "What the game can remember, in the order of the bits of :story. There's room for 8."
  [:asked-for-milk     ; Mom has asked the player to get some milk
   :brought-milk])     ; and she has it

(when (> (count facts) 8)
  (throw (ex-info (str "There are " (count facts) " facts in the story, and :story is a byte: 8") {})))

(defn- fact-bits
  "The mask for a fact, a set of them, or nil."
  [wanted]
  (reduce (fn [bits fact]
            (let [i (.indexOf facts fact)]
              (when (neg? i)
                (throw (ex-info (str (pr-str fact) " isn't one of poco.story/facts: " (pr-str facts)) {:fact fact})))
              (bit-or bits (bit-shift-left 1 i))))
          0
          (cond (nil? wanted) [] (coll? wanted) wanted :else [wanted])))

(defn- item-bits [item] (if item (menu/item-bit item) 0))

(def ^:private talks
  "Every talk, a person's one after another: [{:id (its message's), :of [screen kind], ...} ...]"
  (vec (for [[screen {:keys [npcs]}] world/screens
             {:keys [kind] :as npc} npcs
             [i talk] (map-indexed vector (talk/talks-of npc))]
         (assoc talk :of [screen kind] :id (talk/npc-message screen npc i)))))

(doseq [[of theirs] (group-by :of talks)
        :let [always? (fn [{:keys [has done not-done]}] (not (or has done not-done)))]]
  (when-not (always? (last theirs))
    (throw (ex-info (str "The last of the :talks of " (pr-str of) " has to be one that always fits (no :has, :done or :not-done)") {})))
  (when (some always? (butlast theirs))
    (throw (ex-info (str "One of the :talks of " (pr-str of) " always fits, so the ones after it are never said") {}))))

(when (> (count talks) 255)
  (throw (ex-info (str "There are " (count talks) " talks, and room for 255") {})))

(defn first-talk
  "The number of the first talk of the person of `kind` in `screen`, or nil if they've nothing to say."
  [screen kind]
  (first (keep-indexed (fn [i {:keys [of]}] (when (= of [screen kind]) i)) talks)))

(def tables
  "The talks, for the ROM: a byte each in every table."
  {:talk-has     (mapv (comp item-bits :has) talks)
   :talk-done    (mapv (comp fact-bits :done) talks)
   :talk-not     (mapv (comp fact-bits :not-done) talks)
   :talk-message (mapv (comp talk/number :id) talks)
   :talk-keeps   (mapv #(bit-xor 0xFF (item-bits (:takes %))) talks)
   :talk-does    (mapv (comp fact-bits :does) talks)
   :talk-heart   (mapv #(if (:heart %) 1 0) talks)})
