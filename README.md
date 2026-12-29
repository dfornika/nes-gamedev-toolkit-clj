# NES Game Development Toolkit

Write games for the Nintendo Entertainment System in Clojure. A game is
ordinary Clojure data and functions, and `(build)` turns it into a `.nes`
file that runs in an emulator.

**[Documentation](https://dfornika.github.io/nes-gamedev-toolkit-clj/)** ·
**[Hot-swap demo](https://dfornika.github.io/nes-gamedev-toolkit-clj/demo/)**

![Star Tower, one of the sample games](docs/images/tower.png)

## What's here

- [`libs/zeropage`](libs/zeropage): a 6502 assembler whose source is Clojure
  data, with code generators, subroutines and a test harness.
- [`libs/cartridj`](libs/cartridj): what an NES game needs on top of that.
  Memory, graphics, screens, a game loop, sound, art importers and ROM files.
- [`libs/art-tools`](libs/art-tools): turns art that was not made for the NES into a
  first draft in its colors, to clean up by hand.
- [`games`](games): small sample games, from a cartridge that does nothing up
  to a scrolling platformer.

## Quick start

You need Java and the [Clojure CLI](https://clojure.org/guides/install_clojure).

```bash
git clone https://github.com/dfornika/nes-gamedev-toolkit-clj.git
cd nes-gamedev-toolkit-clj/games/hello
clojure -T:build rom
```

Open `target/roms/hello-alpha.nes` in any NES emulator, such as
[NES.cljs](https://dfornika.github.io/nes-cljs/), which runs in the browser.
Then try [making a game of your own](docs/pages/first-game.md).

## License

[MIT](LICENSE). The art in `games/alienscape` is Hexany Ives's
[Alienscape](https://hexany-ives.itch.io/hexanys-alienscape) pack (CC0).
