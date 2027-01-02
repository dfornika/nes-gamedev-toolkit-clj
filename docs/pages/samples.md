# Sample games

Each one adds something to the one before, so they're good to read in order.
You can play them in [NES.cljs](https://dfornika.github.io/nes-cljs/), which
comes with them, or build one with `clojure -T:build rom` in its folder.

## Ladder

[Source](https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/ladder/src/cljc/ladder/core.cljc).
Five tiny programs, from a cartridge that does nothing to a dot you can steer.
Each one adds a single idea about the NES.

## Hello

![Hello: a face on a blue background](../images/hello.png)

[Source](https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/hello/src/cljc/hello/core.cljc).
A face you can move, with everything written out by hand and explained. Read
this to see what the runtime does for you.

## Jukebox

[Source](https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/jukebox/src/cljc/jukebox/core.cljc).
Plays songs in four parts, turns each part on and off so you can hear it
alone, and plays sound effects over them. It's not in NES.cljs's list, so build it yourself. Put your own tunes in
[`tunes.cljc`](https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/jukebox/src/cljc/jukebox/tunes.cljc).

## Catch the Stars

![Catch the Stars: a face, a star and a spiky ball](../images/catch.png)

[Source](https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/catch/src/cljc/catch/core.cljc).
The first with the runtime: a title screen, a score, an enemy and a game over.

## Star Hopper

![Star Hopper: girders, stars and spikes](../images/hopper.png)

[Source](https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/hopper/src/cljc/hopper/core.cljc).
A one-screen platform game. The file is only its looks, its level and its
numbers. The rules are in
[platform-kit](https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/platform-kit/src/cljc/platform_kit/core.cljc),
which the next three share.

## Alienscape

![Alienscape: a dark, fleshy cave](../images/alienscape.png)

[Source](https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/alienscape/src/cljc/alienscape/core.cljc).
The same rules with very different looks, made from PNG files. The art is
[Hexany's Alienscape](https://hexany-ives.itch.io/hexanys-alienscape), which is
in the public domain.

## Star Tower

![Star Tower: planks and ladders](../images/tower.png)

[Source](https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/tower/src/cljc/tower/core.cljc).
Adds ladders, planks you can jump up through, spikes that fall, and music.

## Star Run

![Star Run: a wide level](../images/star-run.png)

[Source](https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/star-run/src/cljc/star_run/core.cljc).
A level six screens wide, which scrolls.

## Shroomie

![Shroomie: two mushrooms, a beetle and a bee in a forest](../images/shroomie.png)

[Source](https://github.com/dfornika/nes-gamedev-toolkit-clj/blob/main/games/shroomie/src/cljc/shroomie/core.cljc).
One player or two at once, with one camera, and a sky that scrolls slower than the forest (on an
MMC3 cartridge). Down and A rolls, through cracked bricks, and A again leaps out of it. The second level scrolls upward, to the top
of a great tree, and the third goes down inside it, room by room. The fourth goes over rooftops at night,
with tiles and colors of its own, and a moon that goes slower still. Its art and animations come straight from Aseprite files. It's not in
NES.cljs's list yet, so build it yourself. `clojure -T:build dev-rom` makes one with a level select after the title, and
Select to go back to it.
