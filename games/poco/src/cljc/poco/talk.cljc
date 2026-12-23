(ns poco.talk
  "What the game says, in a window over the screen: a frame, with the name of whoever's talking in
  the top of it, and the words typed out a letter at a time (capitals, digits, and ! . , ' : - ? only).

  Words are written as a vector of strings. Each starts a new line of the window, and one that's too
  long for the line is wrapped, so a string can be a whole sentence. Three lines fill the window: then
  it waits for A, and goes on with a clear one. (A string that would be split between two windows
  starts the next one instead.) :page between two strings waits there anyway:

    [\"IT IS DANGEROUS TO GO ALONE!\" :page \"TAKE THE SWORD.\"]

  There's a message for finding each item (so picking one up says what it
  is), for each screen with a :sign in poco.world (read it by facing it and
  pressing A), and for each of a screen's :npcs (talk by facing them, and A). The messages are numbered in the order they're listed
  here, and the game keeps that number in `message`. The words themselves
  are in a bank of the ROM, as tile numbers: first the top of the window's frame (it has the name in it),
  then the letters, with `new-line`, `new-page` and `the-end` among them. `starts` says where each begins."
  (:require [cartridj.font :as font]
            [cartridj.tileset :as tileset]
            [clojure.string :as str]
            [poco.art :as art]
            [poco.items :as items]
            [poco.world :as world]))

(def width "How many letters fit across the window." 24)
(def lines "How many lines of words the window has." 3)
(def frame-width "How many tiles wide the window is, with its frame." (+ width 4))

(def most
  "The most bytes a message can be: the game copies it to the RAM that the screen's blocks are in."
  240)

;; among the letters (which are tile numbers, and lower than these):
(def new-line 0xFD)
(def new-page 0xFE)
(def the-end 0xFF)

(defn talks-of
  "What someone (an :npc of poco.world) can say: their :talks (see poco.story), or the one thing that's their :says."
  [{:keys [says talks]}]
  (or talks (when says [{:says says}])))

(defn npc-message
  "The id of the message that's number `i` of the talks of someone in `screen`: [:npc screen kind],
  and the number too if they have :talks."
  [screen {:keys [kind talks]} i]
  (cond-> [:npc screen kind] talks (conj i)))

(def messages
  "[{:id [:found item] or [:sign screen] or [:npc screen kind]..., :says words, :name who's talking (or nil)} ...]"
  (vec (concat
        (for [{:keys [id name doc]} items/items]
          {:id [:found id] :says [(str "YOU GOT THE " name "!") doc]})
        (for [[screen {:keys [sign]}] world/screens :when sign]
          {:id [:sign screen] :says sign})
        (for [[screen {:keys [npcs]}] world/screens
              {:keys [kind] who :name :as npc} npcs
              [i {:keys [says]}] (map-indexed vector (talks-of npc))]
          {:id (npc-message screen npc i) :says says :name (or who (str/upper-case (name kind)))})
        ;; in a shop (a screen's :wares): what something costs, to someone who hasn't enough
        (for [[screen {:keys [wares]}] world/screens
              {:keys [item price]} wares]
          {:id [:price screen item] :says [(str (:name (items/item item)) ": " price " COINS.") "YOU NEED MORE COINS."]})
        [{:id [:have-one] :says ["YOU ALREADY HAVE ONE."]}])))

(defn number
  "The number of the message with this `id`."
  [id]
  (or (first (keep-indexed (fn [i m] (when (= id (:id m)) i)) messages))
      (throw (ex-info (str "There's no message " (pr-str id)) {:id id}))))

(defn wrap
  "`words` (a string) as lines that fit the window."
  [words]
  (reduce (fn [done word]
            (when (> (count word) width)
              (throw (ex-info (str (pr-str word) " is longer than a line of the window: " width " letters") {})))
            (let [longer (str (peek done) " " word)]
              (if (and (seq done) (<= (count longer) width))
                (conj (pop done) longer)
                (conj done word))))
          []
          (str/split (str/trim words) #"\s+")))

(defn pages
  "The windows it takes to say `says` (see the top of this file): [[line line line] ...]."
  [says]
  (->> says
       (reduce (fn [done words]
                 (if (= :page words)
                   (conj done [])
                   (let [wrapped (wrap words)
                         page (into (or (peek done) []) wrapped)]
                     (cond
                       (<= (count page) lines) (conj (vec (butlast done)) page)
                       :else (into done (map vec (partition-all lines wrapped)))))))
               [])
       (filterv seq)))

(def ^:private extra
  "{character tile} for the letters of the window that aren't cartridj.font's."
  (zipmap (keys art/more-letters) (iterate inc (+ (tileset/tile art/tiles :box-font) (count font/characters)))))

(defn letters
  "The tile numbers that spell `words` in the window."
  [words]
  (vec (mapcat #(if-let [tile (extra %)] [tile] (font/encode (str %) (tileset/tile art/tiles :box-font))) words)))

(defn- top-of-frame
  "The tiles of the top of the window's frame, with `who`'s name in it, if anyone's."
  [who]
  (let [piece #(+ (tileset/tile art/tiles :window) (art/window-pieces %))
        title (if who (letters (str " " who " ")) [])
        room (- frame-width 3 (count title))]
    (when (neg? room)
      (throw (ex-info (str "The name " (pr-str who) " is too long for the window") {})))
    (vec (concat [(piece :top-left) (piece :across)] title (repeat room (piece :across)) [(piece :top-right)]))))

(defn encode
  "A message as the bytes the game reads."
  [{:keys [id says] who :name}]
  (let [bytes (vec (concat (top-of-frame who)
                           (->> (pages says)
                                (map (fn [page] (mapcat identity (interpose [new-line] (map letters page)))))
                                (interpose [new-page])
                                (mapcat identity))
                           [the-end]))]
    (when (> (count bytes) most)
      (throw (ex-info (str "The message " (pr-str id) " is " (- (count bytes) most) " letters too long") {:id id})))
    bytes))

(when (> (count messages) 255)
  (throw (ex-info (str "There are " (count messages) " messages, and room for 255") {})))

(def ^:private encoded (mapv encode messages))

(def table
  "Every message, one after another. They're in a bank of their own (see poco.core/build)."
  (vec (mapcat identity encoded)))

(def starts
  "How far into `table` each message starts."
  (vec (butlast (reductions + 0 (map count encoded)))))
