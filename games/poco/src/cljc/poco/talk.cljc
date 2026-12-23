(ns poco.talk
  "What the game says, in a box over the screen: two lines of words, at most
  28 letters a line (capitals, digits, and ! . : - ? only).

  There's a message for finding each item (so picking one up says what it
  is), for each screen with a :sign in poco.world (read it by facing it and
  pressing A), and for each of a screen's :npcs (talk by facing them, and A). The messages are numbered in the order they're listed
  here, and the game keeps that number in `message`; the words themselves
  are a table in a bank of the ROM, 64 bytes each: two rows of the box, of 32 tiles
  (a blank at each side of the 28 letters)."
  (:require [cartridj.font :as font]
            [cartridj.tileset :as tileset]
            [poco.art :as art]
            [poco.items :as items]
            [poco.world :as world]))

(def width 28)

(def messages
  "[{:id [:found item] or [:sign screen] or [:npc screen kind]..., :lines [first second]} ...]"
  (vec (concat
        (for [{:keys [id name doc]} items/items]
          {:id [:found id] :lines [(str "YOU GOT THE " name "!") doc]})
        (for [[screen {:keys [sign]}] world/screens :when sign]
          {:id [:sign screen] :lines sign})
        (for [[screen {:keys [npcs]}] world/screens
              {:keys [kind says]} npcs]
          {:id [:npc screen kind] :lines says})
        ;; in a shop (a screen's :wares): what something costs, to someone who hasn't enough
        (for [[screen {:keys [wares]}] world/screens
              {:keys [item price]} wares]
          {:id [:price screen item] :lines [(str (:name (items/item item)) ": " price " COINS.") "YOU NEED MORE COINS."]})
        [{:id [:have-one] :lines ["YOU ALREADY HAVE ONE."]}])))

(defn number
  "The number of the message with this `id`."
  [id]
  (or (first (keep-indexed (fn [i m] (when (= id (:id m)) i)) messages))
      (throw (ex-info (str "There's no message " (pr-str id)) {:id id}))))

(defn- row
  "One row of the box: `words` in the middle, as 32 tile numbers."
  [words]
  (when (> (count words) width)
    (throw (ex-info (str (pr-str words) " is longer than " width " letters") {})))
  (font/encode (str "  " words (apply str (repeat (- width (count words)) \space)) "  ")
               (tileset/tile art/tiles :box-font)))

(when (> (count messages) 255)
  (throw (ex-info (str "There are " (count messages) " messages, and room for 255: a bank of the cartridge") {})))

(def table
  "Every message's 64 bytes. They're in a bank of their own (see poco.core/build)."
  (vec (mapcat (fn [{[a b] :lines}] (concat (row a) (row (or b ""))))
               messages)))
