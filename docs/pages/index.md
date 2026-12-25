# Make NES games in Clojure

This toolkit builds games for the Nintendo Entertainment System. A game is
Clojure data and functions, and building it gives you a `.nes` file, which
runs in an emulator.

![Star Tower](../images/tower.png) ![Alienscape](../images/alienscape.png) ![Catch the Stars](../images/catch.png)

Here is code that moves a ball while Right is held, and plays a sound when A
is pressed:

```clojure
[(rt/when-held :right (gen/add16 :ball/x speed))
 (rt/when-pressed :a (sound/play bounce))]
```

Those are function calls that return 6502 instructions, as data. They run
when the game is built, so the NES only gets the instructions.

## Start here

- [Getting started](getting-started.md): install it and build a sample game.
- [Your first game](first-game.md): a whole small game, explained.
- [Hot-swap demo](https://dfornika.github.io/nes-gamedev-toolkit-clj/demo/):
  change a game while it's running, in your browser.

## The two libraries

**zeropage** is about the processor. It has an assembler, functions that write
common pieces of code for you, and a harness for testing the result. It knows
nothing about the NES. See [Writing 6502 code](zeropage.md).

**cartridj** is about the console. It has named variables, tiles drawn as
text, screens, a game loop, sound, art importers and ROM files. See
[Building a game](cartridj.md).

The toolkit is young and still changing, and it isn't published as a package.
You use it from a copy of the repository.
