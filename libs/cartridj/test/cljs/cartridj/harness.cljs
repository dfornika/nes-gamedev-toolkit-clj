(ns cartridj.harness
  "Playing a game on a 6502 by itself, with as little as will do standing in
  for the rest of the NES. For tests: of a game's rules, and of how long it takes.

    (let [m (boot! (console (hopper/build)))]
      (frames! m 2)
      (press! m :start)
      (state m)                                  ; => :playing
      (place! m :player 32 208)
      (hold! m :right)
      (frames! m 60)
      (where m :player)                          ; => [x y]
      (objects m :thing [:star :spike]))         ; => [{:slot 0 :type :star :x 32 :y 64 :dir 0} ...]

  The PPU always says it's in vertical blank, writes to hardware registers
  just land in memory (so a test can look at the last one), there's a
  controller, and the test says when a frame ends. For what's on the screen
  there's cartridj.frames (in games/live), which has a whole console.

  It relies on two labels that programs made by cartridj.runtime have (and
  games/hello): :main (the top of the main loop) and :wait-for-frame (where
  the main loop waits for the NMI).

  The CPU, and looking at memory by name, are zeropage.harness's. Its
  functions for memory are here too, so most tests only need this."
  (:require [clojure.string :as str]
            [zeropage.cpu :as cpu]
            [zeropage.harness :as bare]))

(def address-of bare/address-of)
(def peek-at bare/peek-at)
(def bytes-at bare/bytes-at)
(def word-at bare/word-at)
(def signed-word-at bare/signed-word-at)
(def poke-at! bare/poke-at!)

;; ---------------------------------------------------------------------------
;; The console

(def ^:private button-bits
  ;; in the order the controller reports them
  [:a :b :select :start :up :down :left :right])

(defn- mmc1-bus
  "A bus layer for an MMC1 cartridge (mapper 1, as cartridj.mmc1 builds
  them): $C000-$FFFF is the last bank of `rom` (the whole .nes file, a
  Uint8Array), and $8000-$BFFF the bank the program has switched in with
  its five writes to the program register ($E000). That's all of the
  chip this does: program mode 3, which is what cartridj sets up. (`state`,
  an atom, also keeps the number last written to the first tile register,
  $A000, as :tile-bank, for a test to look at.)"
  [^js rom state]
  (let [banks (aget rom 4)]
    (reset! state {:bank 0 :tile-bank 0 :shift 0 :count 0})
    (fn [{:keys [read write]}]
      {:read (fn [addr]
               (if (< addr 0x8000)
                 (read addr)
                 (let [bank (if (< addr 0xC000) (mod (:bank @state) banks) (dec banks))]
                   (aget rom (+ 16 (* bank 0x4000) (bit-and addr 0x3FFF))))))
       :write (fn [addr value]
                (if (< addr 0x8000)
                  (write addr value)
                  (if (pos? (bit-and value 0x80))
                    (swap! state assoc :shift 0 :count 0)
                    (let [{:keys [shift count]} @state
                          shift (bit-or shift (bit-shift-left (bit-and value 1) count))]
                      (if (< count 4)
                        (swap! state assoc :shift shift :count (inc count))
                        (do (when (= 3 (bit-and (bit-shift-right addr 13) 3))   ; the program register
                              (swap! state assoc :bank (bit-and shift 0x0F)))
                            (when (= 1 (bit-and (bit-shift-right addr 13) 3))   ; the first tile register
                              (swap! state assoc :tile-bank shift))
                            (swap! state assoc :shift 0 :count 0)))))))})))

(defn console
  "`built` (what a game's `build` returns) loaded and ready to `boot!`. An
  MMC1 cartridge (:mapper 1) has its banks, and bank switching, as the
  chip does it.
  Returns a machine (see zeropage.harness/machine) with the game's :labels,
  :symbols and :memory."
  ([built] (console built {}))
  ([{:keys [prg labels symbols memory rom mapper]} {:keys [cpu] :or {cpu bare/*cpu*}}]
   (let [org (- 0x10000 (count prg))
         held (atom #{})      ; the buttons down now
         reading (atom 0)     ; which button the next read of $4016 gives
         controller (fn [{:keys [read write]}]
                      {:read (fn [addr]
                               (if (= addr 0x4016)
                                 (let [button (get button-bits @reading)]
                                   (swap! reading inc)
                                   (if (contains? @held button) 1 0))
                                 (read addr)))
                       :write (fn [addr value]
                                ;; writing 1 makes the controller start again from A
                                (when (and (= addr 0x4016) (odd? value)) (reset! reading 0))
                                (write addr value))})
         ;; video memory, as far as writes through $2006 and $2007 go: a test can
         ;; look at what the game drew (`:vram`, 16 KB)
         vram (js/Uint8Array. 0x4000)
         ppu (atom {:high? true :address 0 :step 1})
         video (fn [{:keys [read write]}]
                 {:read (fn [addr]
                          (when (= addr 0x2002) (swap! ppu assoc :high? true))   ; reading the status restarts the address
                          (read addr))
                  :write (fn [addr value]
                           (case addr
                             0x2000 (swap! ppu assoc :step (if (pos? (bit-and value 4)) 32 1))
                             0x2006 (swap! ppu (fn [p] (if (:high? p)
                                                         (assoc p :high? false :address (bit-or (bit-and (:address p) 0xFF) (bit-shift-left (bit-and value 0x3F) 8)))
                                                         (assoc p :high? true :address (bit-or (bit-and (:address p) 0x3F00) value)))))
                             0x2007 (let [{:keys [address step]} @ppu]
                                      (aset vram (bit-and address 0x3FFF) value)
                                      (swap! ppu assoc :address (+ address step)))
                             nil)
                           (write addr value))})
         mmc1 (atom nil)
         {:keys [^js mem] :as m} (bare/machine prg org {:cpu cpu
                                                        :bus (if (= 1 mapper)
                                                               (comp controller video (mmc1-bus (js/Uint8Array.from (clj->js rom)) mmc1))
                                                               (comp controller video))})]
     (aset mem 0x2002 0x80)   ; PPUSTATUS: always 'in vertical blank'
     (assoc m :held held :labels labels :symbols symbols :memory memory :vram vram :mmc1 mmc1))))

(defn boot!
  "Run from RESET to the top of the main loop. Returns the machine."
  [{c :cpu :keys [labels] :as m}]
  (cpu/jump-to-reset-vector! c)
  (bare/run-until! m (:main labels) 1000000)
  m)

(defn hold!
  "Hold down exactly these buttons (keywords like :start, :left) from now on."
  [m & buttons]
  (reset! (:held m) (set buttons))
  m)

(defn frame!
  "Run one frame: the main loop until it waits, the NMI handler, and on
  to the top of the main loop. Returns the CPU cycles each took,
  {:update n :nmi n}, so a test can check they fit: a frame is 29,780
  cycles, and the NMI handler should finish within the 2,270 of vertical
  blank (less the 513 that copying the sprites takes on a real NES, which
  isn't counted here)."
  [{c :cpu :keys [labels] :as m}]
  (let [waiting (:wait-for-frame labels)
        update (bare/run-until! m waiting 1000000)
        nmi (+ (cpu/nmi! c) (bare/run-until! m waiting))]
    (bare/run-until! m (:main labels))
    {:update update :nmi nmi}))

(defn frames!
  "Run `n` frames. Returns the machine."
  [m n]
  (dotimes [_ n] (frame! m))
  m)

(defn press!
  "Tap a button: down for a frame, then up for one. Returns the machine."
  [m button]
  (hold! m button) (frame! m)
  (hold! m) (frame! m)
  m)

;; ---------------------------------------------------------------------------
;; What's in a game's memory
;;
;; The game's own declarations (see cartridj.memory) say how big things are.

(defn state
  "Which of the game's :states it's in: :playing."
  [{:keys [symbols] :as m}]
  (let [n (peek-at m :rt/state)]
    (some (fn [[k v]] (when (and (= "state" (namespace k)) (= n v)) (keyword (name k)))) symbols)))

(defn- declared [m name]
  (or (first (filter #(= name (:name %)) (:variables (:memory m))))
      (throw (ex-info (str "The game has no variable " name) {:name name}))))

(defn- wide?
  "Is `name`, a variable or a struct's field (:player/x), a 16.8 position, and not an 8.8 one?"
  [m name]
  (let [{:keys [type]} (declared m (keyword (or (namespace name) (clojure.core/name name))))
        type (if (namespace name) (get (into {} (second type)) (keyword (clojure.core/name name))) type)]
    (case type
      :u16.8 true
      (:u8.8 :s8.8) false
      (throw (ex-info (str name " isn't a fixed-point variable, but " (pr-str type)) {:name name})))))

(defn whole-at
  "The whole pixels of a fixed-point variable (:u8.8 or :u16.8)."
  [m name]
  (let [at (inc (address-of m name))]
    (if (wide? m name) (word-at m at) (peek-at m at))))

(defn set-whole!
  "Put a fixed-point variable at this many pixels exactly."
  [m name pixels]
  (apply poke-at! m name 0 (bit-and pixels 0xFF) (when (wide? m name) [(bit-shift-right pixels 8)])))

(defn- field [thing k] (keyword (name thing) (name k)))

(defn where
  "[x y] in whole pixels of something with fixed-point :x and :y: (where m :player)."
  [m thing]
  [(whole-at m (field thing :x)) (whole-at m (field thing :y))])

(defn place!
  "Put it there. Its speed and the rest are as they were."
  [m thing x y]
  (set-whole! m (field thing :x) x)
  (set-whole! m (field thing :y) y))

(defn objects
  "The objects there are in a pool (see cartridj.objects), called `name`, whose types are
  `types`, in the order the pool has them: [{:slot 0 :type :star :x 32 ...} ...], with all their
  fields. One that's kept as two bytes, :x and :x-hi, is put together as :x."
  [m name types]
  (let [[kind size fields] (:type (declared m name))
        _ (when-not (= :soa kind) (throw (ex-info (str name " isn't a pool of objects") {:name name})))
        fields (map first fields)]
    (vec (for [slot (range size)
               :let [at (fn [k] (peek-at m (field name k) slot))
                     type (at :type)]
               :when (pos? type)]
           (into {:slot slot :type (nth types (dec type))}
                 (for [k fields
                       :let [hi (keyword (str (clojure.core/name k) "-hi"))]
                       :when (not (or (= :type k) (str/ends-with? (clojure.core/name k) "-hi")))]
                   [k (+ (at k) (if (some #{hi} fields) (* 256 (at hi)) 0))]))))))

(defn remove-objects!
  "Take the ones away that `pred` is true of (see `objects`)."
  [m name types pred]
  (doseq [{:keys [slot] :as object} (objects m name types) :when (pred object)]
    (poke-at! m (+ (address-of m (field name :type)) slot) 0))
  m)

(defn sprites
  "The sprites the game has drawn, without the hidden ones: [[y tile attributes x] ...]."
  [m]
  (vec (for [i (range 64)
             :let [sprite (bytes-at m (+ 0x200 (* 4 i)) 4)]
             :when (< (first sprite) 0xEF)]
         sprite)))
