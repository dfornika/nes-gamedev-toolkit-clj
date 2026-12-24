(ns cartridj.hotswap
  "Hot-swapping a game's code while it runs, keeping its state: step 3 of
  cartridj's ROADMAP.md. Rebuild the game, then

    (swap! m old-build new-build)

  and the running console `m` (a nes.machine) carries on with the new
  code, where it was: the player where they were, the score as it was.

  How, given what a build returns (its :rom, :labels and :memory, the
  same data as its names file):

  1. Run `m` on to a frame boundary: the old build's `:main` label, the top
     of the runtime's main loop, with the stack empty (so not inside the
     NMI handler, and no return addresses into the old code anywhere).
  2. Lay RAM out afresh for the new build, copying each variable's bytes
     from its old address to its new one, matched by name. A struct's or
     a structure of arrays' fields are matched by name too, so adding a
     field keeps the others. A variable that's new, or whose type has
     changed, gets its default: 0, as the reset code leaves it. Enums are
     matched by the names of their values (so :rt/state stays in the same
     state even if the states are reordered).
  3. 16-bit variables that point into the old ROM (the current screen's
     map of what's solid, the song playing) are moved to the same place in
     the new ROM: the same label, the same distance past it.
  4. Put the new program and tiles into the cartridge in place, and the
     new palettes into the PPU. Nothing is reset: the PPU, the
     cartridge's mapper and the sound chip carry on.
  5. Start the CPU at the new build's `:main`.
  6. Optionally (`:restart? true`) restart the current state (as
     cartridj.runtime/restart does), so its entry action draws it again
     from the new data. Off by default, since an entry action usually
     puts the player back at the start too.

  Nothing changes in the ROMs a game builds, in cartridj or in nes-cljs:
  the swap is done from outside, through the machine's RAM, cartridge and
  registers. That limits it, for now, to cartridges of the same size and
  mapper (the new PRG and CHR must fit the old ones' places). Games built
  with cartridj.runtime only: it relies on the runtime's `:main` loop."
  (:refer-clojure :exclude [swap!])
  (:require [nes.cartridge :as cart]
            [nes.cpu.registers :refer [reg set-reg!]]
            [nes.machine :as machine]
            [nes.ppu.registers :as r]))

;; ---------------------------------------------------------------------------
;; Types and their sizes (as cartridj.memory lays them out)

(def ^:private scalar-sizes {:u8 1 :s8 1 :bool 1 :u16 2 :u8.8 2 :s8.8 2 :u16.8 3})

(defn- enum? [t] (and (vector? t) (= :enum (first t))))

(defn- scalar-size [t]
  (or (scalar-sizes t)
      (when (and (vector? t) (#{:enum :bits} (first t))) 1)
      (throw (ex-info (str "Not a type cartridj.memory knows: " (pr-str t)) {:type t}))))

(defn- fields
  "A struct's or a structure of arrays' fields: {name [offset type]}.
  `stride` is how far apart one field starts from the next per byte of the
  field before (1 for a struct, n for a structure of arrays of n)."
  [pairs stride]
  (first (reduce (fn [[out at] [k t]]
                   [(assoc out k [at t]) (+ at (* stride (scalar-size t)))])
                 [{} 0] pairs)))

;; ---------------------------------------------------------------------------
;; Moving values from the old layout to the new one

(defn- enum-value
  "Value `v` of enum type `old-t`, as the same name in enum type `new-t`
  (0 if the new type hasn't got it)."
  [old-t new-t v]
  (let [n (get (second old-t) v)]
    (or (some (fn [[i nm]] (when (= nm n) i)) (second new-t)) 0)))

(defn- label-at
  "The label in `labels` ({name address}) nearest at or before `addr`."
  [labels addr]
  (reduce (fn [best [k a]]
            (if (and (<= a addr) (or (nil? best) (> a (second best)))) [k a] best))
          nil labels))

(defn- copy-scalar!
  "Copy one value of type `old-t` at `from` (in `old-ram`) to `to` (in
  `new-ram`), as type `new-t`. Returns what was done: :copied, :remapped
  (an enum), :rebased (a pointer into the ROM, moved), or nil (types
  differ: left at its default)."
  [ctx old-ram new-ram from old-t to new-t]
  (cond
    (and (enum? old-t) (enum? new-t))
    (do (aset new-ram to (enum-value old-t new-t (aget old-ram from)))
        (if (= old-t new-t) :copied :remapped))

    (not= old-t new-t) nil

    (= :u16 new-t)
    (let [v (bit-or (aget old-ram from) (bit-shift-left (aget old-ram (inc from)) 8))
          [label at] (when (>= v 0x8000) (label-at (:old-labels ctx) v))
          moved (when-let [new-at (and label (get (:new-labels ctx) label))]
                  (+ new-at (- v at)))
          v' (or moved v)]
      (aset new-ram to (bit-and v' 0xFF))
      (aset new-ram (inc to) (bit-shift-right v' 8))
      (if (and moved (not= moved v)) :rebased :copied))

    :else
    (do (dotimes [i (scalar-size new-t)]
          (aset new-ram (+ to i) (aget old-ram (+ from i))))
        :copied)))

(defn- copy-variable!
  "Copy variable `ov` (old layout) into `nv`'s place (new layout). Returns
  a list of [name what-was-done] (see `copy-scalar!`)."
  [ctx old-ram new-ram {ot :type ok :kind oa :addr :as ov} {nt :type nk :kind na :addr nm :name}]
  (cond
    ;; structs: field by field
    (and (= ok nk :struct))
    (let [of (fields (second ot) 1), nf (fields (second nt) 1)]
      (for [[k [noff nft]] nf
            :let [[ooff oft] (get of k)]]
        [(keyword (name nm) (name k))
         (when oft (copy-scalar! ctx old-ram new-ram (+ oa ooff) oft (+ na noff) nft))]))

    ;; structures of arrays: a table per field, if there are as many objects
    (and (= ok nk :soa) (= (second ot) (second nt)))
    (let [n (second nt)
          of (fields (nth ot 2) n), nf (fields (nth nt 2) n)]
      (for [[k [noff nft]] nf
            :let [[ooff oft] (get of k)]]
        [(keyword (name nm) (name k))
         (when oft
           (last (mapv (fn [i]
                    (copy-scalar! ctx old-ram new-ram (+ oa ooff (* i (scalar-size oft)))
                                  oft (+ na noff (* i (scalar-size nft))) nft))
                       (range n))))]))

    ;; arrays of the same kind of thing: as many as both have
    (and (= ok nk :array) (= (nth ot 2) (nth nt 2)))
    (let [elem (nth nt 2), size (scalar-size elem)]
      [[nm (last (mapv (fn [i]
                         (copy-scalar! ctx old-ram new-ram (+ oa (* i size)) elem (+ na (* i size)) elem))
                       (range (min (second ot) (second nt)))))]])

    (= ok nk :scalar)
    [[nm (copy-scalar! ctx old-ram new-ram oa ot na nt)]]

    :else [[nm nil]]))

(defn carry-over
  "The new build's RAM (2 KB), laid out as its variables are, with each
  variable's value taken by name from `old-ram` (laid out as the old
  build's). Returns {:ram the new RAM, :report {:copied [names] :remapped
  [...] :rebased [...] :defaulted [...]}}. A pure function: neither build
  nor `old-ram` is changed."
  [old-build new-build ^js old-ram]
  (let [old-vars (into {} (map (juxt :name identity)) (get-in old-build [:memory :variables]))
        ctx {:old-labels (:labels old-build) :new-labels (:labels new-build)}
        new-ram (js/Uint8Array. 0x800)
        results (doall
                 (mapcat (fn [nv]
                           (if-let [ov (old-vars (:name nv))]
                             (copy-variable! ctx old-ram new-ram ov nv)
                             [[(:name nv) nil]]))
                         (get-in new-build [:memory :variables])))]
    {:ram new-ram
     :report (reduce (fn [acc [k what]] (update acc (or what :defaulted) (fnil conj []) k))
                     {} results)}))

;; ---------------------------------------------------------------------------
;; The machine

(defn- ines-parts
  "The PRG and CHR parts of an iNES file's bytes."
  [rom]
  (let [rom (vec rom)
        prg (* 0x4000 (nth rom 4)), chr (* 0x2000 (nth rom 5))
        start (if (bit-test (nth rom 6) 2) (+ 16 512) 16)]  ; a 512-byte trainer
    {:prg (subvec rom start (+ start prg))
     :chr (subvec rom (+ start prg) (+ start prg chr))
     :mapper (bit-or (bit-shift-right (nth rom 6) 4) (bit-and (nth rom 7) 0xF0))}))

(defn- label! [build k]
  (or (get-in build [:labels k])
      (throw (ex-info (str "This build has no " k " label: hot-swapping needs a game built with cartridj.runtime") {}))))

(defn to-frame-boundary!
  "Run `m` until its CPU is at `main` (an address: the top of the main
  loop) with the stack empty. Returns the number of instructions that
  took; throws after `limit` of them (default: about five frames' worth)."
  ([m main] (to-frame-boundary! m main 150000))
  ([m main limit]
   (let [cpu (:cpu m)]
     (loop [n 0]
       (cond
         (and (== main (reg cpu :pc)) (== 0xFF (reg cpu :sp))) n
         (>= n limit) (throw (ex-info (str "Didn't reach the main loop ($" (.toString main 16)
                                           ") in " limit " instructions") {:pc (reg cpu :pc)}))
         :else (do (machine/step! m false) (recur (inc n))))))))

(defn swap!
  "Swap `new-build`'s code into the console `m`, which is running
  `old-build`, keeping the game's state (see the namespace docstring).
  Builds are what a game's `build` returns. Options:

    :restart?  true to run the current state's entry action again
               (default false)

  Returns a report: {:steps instructions run to reach the frame boundary,
  :copied :remapped :rebased :defaulted (variable names)}."
  ([m old-build new-build] (swap! m old-build new-build {}))
  ([m old-build new-build {:keys [restart?]}]
   (let [old-parts (ines-parts (:rom old-build))
         {:keys [prg chr mapper]} (ines-parts (:rom new-build))
         cart-prg (cart/prg (:cart m)), cart-chr (cart/chr (:cart m))]
     (when-not (= mapper (:mapper old-parts))
       (throw (ex-info "The new build has a different mapper: it can't be swapped in" {})))
     (when-not (and (= (count prg) (.-length cart-prg))
                    (or (empty? chr) (= (count chr) (.-length cart-chr))))
       (throw (ex-info "The new build's program or tiles are a different size: it can't be swapped in"
                       {:prg [(count prg) (.-length cart-prg)] :chr [(count chr) (.-length cart-chr)]})))
     (let [steps (to-frame-boundary! m (label! old-build :main))
           ^js ram (:ram m)
           {new-ram :ram report :report} (carry-over old-build new-build (js/Uint8Array.from ram))]
       ;; RAM, program, tiles
       (.set ram new-ram)
       (.set cart-prg (js/Uint8Array.from prg))
       (when (seq chr) (.set cart-chr (js/Uint8Array.from chr)))
       ;; the palettes, as the reset code writes them (through $3F00-$3F1F,
       ;; where $3F10 is $3F00 again, and so on)
       (when-let [at (get-in new-build [:labels :palettes])]
         (let [pal (:palette (:ppu m))]
           (dotimes [i 32]
             (aset pal (r/palette-index (+ 0x3F00 i))
                   (bit-and (machine/peek-cpu m (+ at i)) 0x3F)))))
       ;; on into the new main loop
       (let [cpu (:cpu m)]
         (set-reg! cpu :pc (label! new-build :main))
         (set-reg! cpu :sp 0xFF))
       (when restart?
         (when-let [addr (get-in new-build [:memory :symbols :rt/state])]
           (aset ram addr 0xFF)))
       (assoc report :steps steps)))))
