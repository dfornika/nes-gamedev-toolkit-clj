(ns zeropage.harness
  "Running assembled code on a 6502 by itself: no PPU, no sound, just the
  CPU and 64 KB of plain memory. For testing routines (in `npm test`, or
  at the REPL) and for counting how many cycles they take.

    (run-routine [[:lda [:imm 2]] [:clc] [:adc :n] [:sta :n] [:rts]]
                 {:symbols {:n 0x10} :memory {0x10 40}})
    ;; => {:a 42 ... :cycles 16 :peek f}, and ((:peek result) 0x10) => 42

  Which CPU: zeropage.cpu.simple, unless you say otherwise. Any CPU that
  implements zeropage.cpu/Cpu will do. Give one function as `:cpu` to
  `machine` or `run-routine`, or bind `*cpu*` to run a whole set of tests
  on it:

    (binding [*cpu* nes.cpu.zeropage/create] (run-routine ...))

  For a whole NES game, with a controller and frames, see cartridj.harness."
  (:require [zeropage.asm :as asm]
            [zeropage.sub :as sub]
            [zeropage.cpu :as cpu]
            [zeropage.cpu.simple :as simple]))

(def ^:dynamic *cpu*
  "The CPU the harness makes when it isn't given one: a function from a
  bus to a zeropage.cpu/Cpu."
  simple/create)

(defn flat-bus
  "A bus over `mem`, a Uint8Array of 64 KB: every address is plain memory,
  except that writes to $8000 and up are ignored, as ROM."
  [^js mem]
  {:read (fn [addr] (aget mem addr))
   :write (fn [addr v] (when (< addr 0x8000) (aset mem addr v)))})

(defn machine
  "A CPU over 64 KB of flat memory, with `bytes` loaded at `org`.
  Returns {:mem (a Uint8Array) :cpu :bus}. Options: :cpu (see `*cpu*`),
  and :bus, a function from the flat bus to the one the CPU gets (to put
  hardware in front of some addresses)."
  ([bytes org] (machine bytes org {}))
  ([bytes org {:keys [cpu bus] :or {cpu *cpu* bus identity}}]
   (let [mem (js/Uint8Array. 0x10000)
         b (bus (flat-bus mem))]
     (.set mem (clj->js bytes) org)
     {:mem mem :cpu (cpu b) :bus b})))

(defn pc
  "Where the machine's CPU is now."
  [m]
  (:pc (cpu/registers (:cpu m))))

(defn run-until!
  "Step the CPU until the program counter is `addr`. Returns the cycles
  that took. Throws if it takes more than `max-cycles` (default 100,000:
  about three frames), or reaches a byte that isn't an instruction."
  ([m addr] (run-until! m addr 100000))
  ([{c :cpu :as m} addr max-cycles]
   (loop [total 0]
     (let [at (pc m)]
       (cond
         (= addr at) total
         (> total max-cycles)
         (throw (ex-info (str "Still running after " max-cycles " cycles, at $" (.toString at 16)) {:pc at}))
         :else
         (let [cycles (cpu/step! c)]
           (when-not cycles
             (throw (ex-info (str "Not an instruction at $" (.toString at 16)) {:pc at})))
           (recur (+ total cycles))))))))

(def ^:private return-address
  "Where a routine under test returns to: nothing is there, it's just a
  place to stop."
  0xFFF0)

(defn run-routine
  "Assemble `forms` (a routine ending in RTS, with any subroutines it
  calls), call it, and return the CPU's registers when it returns:

    {:a :x :y :sp :p   registers (p is the flags byte)
     :carry? :zero? :negative?
     :cycles           CPU cycles it took, including the final RTS
     :peek             (peek addr) -> the byte there afterwards
     :labels}

  Options:
    :symbols     as for asm/assemble
    :a :x :y     registers on entry (default 0)
    :memory      {addr byte, or addr [bytes...]} to set up first
    :org         where to put the routine (default $8000)
    :max-cycles  give up after this many (default 100,000)
    :cpu         which CPU (see `*cpu*`)"
  ([forms] (run-routine forms {}))
  ([forms {:keys [symbols a x y memory org max-cycles cpu]
           :or {symbols {} a 0 x 0 y 0 org 0x8000 max-cycles 100000 cpu *cpu*}}]
   (let [{:keys [bytes labels]} (asm/assemble (:code (sub/link forms)) {:org org :symbols symbols})
         {:keys [^js mem] c :cpu :as m} (machine bytes org {:cpu cpu})
         ;; RTS goes to the address on the stack plus one
         ret (dec return-address)]
     (doseq [[addr v] memory]
       (.set mem (clj->js (if (sequential? v) v [v])) addr))
     (aset mem 0x1FF (bit-shift-right ret 8))
     (aset mem 0x1FE (bit-and ret 0xFF))
     (cpu/set-registers! c {:sp 0xFD :a a :x x :y y :pc org})
     (let [cycles (run-until! m return-address max-cycles)
           {:keys [p] :as regs} (cpu/registers c)]
       {:a (:a regs) :x (:x regs) :y (:y regs) :sp (:sp regs) :p p
        :carry? (pos? (bit-and p cpu/C))
        :zero? (pos? (bit-and p cpu/Z))
        :negative? (pos? (bit-and p cpu/N))
        :cycles cycles
        :peek #(aget mem %)
        :labels labels}))))

;; ---------------------------------------------------------------------------
;; Looking at a program's memory by name
;;
;; A machine with :symbols and :labels ({name address}: put them there with
;; assoc) has names for its addresses. These take a name or a number.

(defn address-of
  "The address of `name`, a symbol or label of the program's. (A number is already one.)"
  [{:keys [symbols labels]} name]
  (if (keyword? name)
    (or (get symbols name) (get labels name)
        (throw (ex-info (str "The program has nothing called " name) {:name name})))
    name))

(defn peek-at
  "The byte at `addr` (a number, or one of the program's names), or `offset` bytes after it."
  ([m addr] (peek-at m addr 0))
  ([{:keys [^js mem] :as m} addr offset]
   (aget mem (+ (address-of m addr) offset))))

(defn bytes-at
  "The `n` bytes from `addr` on."
  [m addr n]
  (mapv #(peek-at m addr %) (range n)))

(defn word-at
  "The 16-bit number at `addr`, low byte first."
  [m addr]
  (+ (peek-at m addr) (* 256 (peek-at m addr 1))))

(defn signed-word-at
  "The same, as a number from -32,768 to 32,767. An 8.8 speed is in 256ths."
  [m addr]
  (let [n (word-at m addr)]
    (if (>= n 0x8000) (- n 0x10000) n)))

(defn poke-at!
  "Store `values` from `addr` (a number or a name) on. Returns the machine."
  [{:keys [^js mem] :as m} addr & values]
  (let [addr (address-of m addr)]
    (doseq [[i v] (map-indexed vector values)]
      (aset mem (+ addr i) v))
    m))
