# Testing and hot-swapping

Generated code can be run without an emulator window, so games can have
ordinary tests. These tools are ClojureScript and run in Node. The games' tests
need a copy of [nes-cljs](https://github.com/dfornika/nes-cljs) next to this
repository.

```bash
cd games
npm install
npm run test:node
```

`./run-tests.sh shroomie` runs one game's tests (or several games'), and with no
names it runs them all, a few at a time, which is quicker. Pull requests only run the
tests that what they change can affect.

## Test a game's logic

[`cartridj.harness`](https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/libs/cartridj/test/cljs/cartridj/harness.cljs)
runs a game's program on a 6502, with just enough of an NES around it, and lets you
hold buttons and look at variables by name:

```clojure
(let [m (harness/boot! (harness/console (hello/build)))]
  (harness/hold! m :a)
  (harness/frames! m 3)
  (is (= 1 (harness/peek-at m :color))))
```

It knows how a game keeps things, so you can ask which state it's in, move the
player, or list the enemies:

```clojure
(harness/state m)                            ; => :playing
(harness/place! m :player 32 208)
(harness/where m :player)                    ; => [32 208]
(harness/objects m :thing [:star :spike])    ; => [{:slot 0 :type :star :x 32 :y 64 ...} ...]
```

It counts processor cycles too, so a test can check that a frame's work fits in
a frame.

To test one piece of code by itself, without an NES, use `run-routine` from
[`zeropage.harness`](https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/libs/zeropage/test/cljs/zeropage/harness.cljs).

## Test what's on screen

[`cartridj.frames`](https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/live/src/cartridj/frames.cljs)
plays a game on NES.cljs's console, picture chip included, and saves what it
drew:

```clojure
(def m (frames/machine (:rom (hopper/build))))
(frames/run! m [[30 #{}] [2 #{:start}] [60 #{:right}]])
(frames/write-png! "hopper.png" (frames/picture m))
```

The screenshots on this site were made that way.

## Hot-swapping

You can put a new build into a game that's running, without starting it again.
Variables are matched by name between the two builds, so the player stays where
they were and the score is kept.

[Try it in your browser](https://dfornika.github.io/nes-gamedev-toolkit-clj/demo/),
or use it on your own code with
[live coding](getting-started.md#live-coding-in-the-browser). If you're playing
a game from the REPL, `(hot-swap! (hopper.core/build))` does it once.

Two limits for now: both builds must be the same size of cartridge, and a
variable whose type has changed starts again at 0.
