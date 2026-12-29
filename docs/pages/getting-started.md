# Getting started

## What you need

- Java 21 (what the tests use) and the
  [Clojure CLI](https://clojure.org/guides/install_clojure), to build games.
- An NES emulator. [NES.cljs](https://dfornika.github.io/nes-cljs/) runs in
  the browser, and was made alongside this toolkit.
- Node.js, only for live coding in the browser and for running the games' tests.

## Build a sample game

```bash
git clone https://github.com/dfornika/nes-gamedev-toolkit-clj.git
cd nes-gamedev-toolkit-clj/games/hello
clojure -T:build rom
```

That writes two files to `target/roms`:

- `hello-alpha.nes` is the game.
- `hello-alpha.debug.edn` is its *names file*: what each variable and piece of
  code is called. Load it into NES.cljs beside the game, and its inspectors
  show your names instead of bare addresses.

## Live coding in the browser

You can also run games inside NES.cljs from a REPL. This needs a copy of
nes-cljs next to this repository:

```bash
git clone https://github.com/dfornika/nes-cljs.git
cd nes-gamedev-toolkit-clj/games
npm install
npm run live
```

Open <http://localhost:9500>. Then, in another terminal, from `games`:

```bash
npx shadow-cljs cljs-repl live
```

Now play a game and watch its source:

```clojure
(cartridj.live/watch! #(hopper.core/build))
```

Edit `games/hopper/src/cljc/hopper/core.cljc` and save. The game is rebuilt
and swapped in while it runs, and the player and score stay as they were.
[More about hot-swapping](testing.md#hot-swapping).

## Where things are

| Folder | What's in it |
| --- | --- |
| `libs/zeropage` | The 6502 assembler, code generators and test harness |
| `libs/cartridj` | The NES part: memory, graphics, runtime, sound, ROM files |
| `libs/asset-tools` | Turning pictures and MIDI files into data a game builds from |
| `games` | The [sample games](samples.md) |
| `games/live` | The frame runner and hot-swapping |
| `docs` | These pages |

Next: [make a game of your own](first-game.md).
