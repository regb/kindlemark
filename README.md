![Kindlemark](docs/banner.png)

**[Play it in the browser](https://regb.github.io/kindlemark/)**

A 4X game of light and dark, small enough to be learned in one sitting. It is built with
[SGL](https://github.com/regb/scala-game-library), the Scala Game Library, and was made to stress
it: a world in hexagons, dense screens, rivals that think, saves. One player, no network.

There is no sun. Only lit land can be used: cities light the land around them, and lamp posts
light more. After ten days there are four nights, in which light shrinks and things come out
of the dark. Found cities, learn, trade with neighbors or fight them, and win by building the
three parts of the Great Lantern, by taking every other city, or by score after 150 turns.

It runs on the desktop (JVM and native) and in the browser, from the same code.

| | |
| --- | --- |
| ![A realm at turn 52](docs/screenshots/play.png) | ![The same lands at night](docs/screenshots/night.png) |
| ![A city, and what it could make](docs/screenshots/city.png) | ![What there is to learn](docs/screenshots/science.png) |
| ![The other nations](docs/screenshots/nations.png) | ![The guide, at the first city](docs/screenshots/guide.png) |

## Playing

A guide shows the first steps, one at a time, and points at where to press. It can be put away,
and is in the Options. Help, with the key H, has the rules and the keys.

Click one of yours to choose it, and right-click a tile to send it there. Drag to look around,
and zoom with the wheel; on a touch screen, tap, drag and pinch. The keys:

- Enter does what is left to do, or ends the turn. Tab chooses the next one who waits for
  orders, Esc lets go of it or leaves a screen, and Z takes back what was done.
- The arrows look around, and C looks at the capital. R opens the science, N the nations, H the
  help and M the menu. Y shows what each tile gives.
- For the one chosen: B founds a city, 1 to 6 improve the land, A works or explores alone,
  F guards or sleeps, G goes somewhere, Space skips the turn and X wakes up.

## Building

It builds with [Bazel](https://bazel.build/): install
[Bazelisk](https://github.com/bazelbuild/bazelisk), which downloads the pinned Bazel, and Bazel
downloads the rest.

    bazel run //:desktop-lwjgl     # a window, on the JVM
    bazel run //:html5             # http://localhost:8080
    bazel run //:desktop-native    # needs clang, SDL2, SDL2_image, FreeType and OpenGL ES

## How it is made

`game/` is the rules. It needs nothing of SGL, and knows nothing of any screen.

- `State` is all of a game at one moment, and never changes. `Engine.run` makes the next one of
  a `Command`, or says why not: there is no other way. What is worked out from a state can be
  kept, since it is never out of date, and what was done is taken back by keeping the one before.
- `PlayerView` is a game as one player knows it. Rivals decide with it (`Ai`), and the interface
  shows it. Neither can get at the state itself.
- `Session` is a game of one person. It plays others out in steps that go between frames, which
  works on platforms without threads, and hands over the `Event`s that the person has witnessed.
- All numbers are whole, and all chance comes from `Dice`, so the same commands lead to the same
  game on every platform. `Codec` writes games as JSON.
- `assets/text/game.json` has all that can be looked up. `Rules.read` refuses what does not hang
  together, with everything that is wrong.

`view/` is the game on the GameObject engine of SGL, and the interface with SGL's `//modules/ui`.

- `Play` is what one looks at and has chosen. It passes on what the player wants, and decides
  nothing about the game.
- `Showing` turns events into what is seen and heard. Things happen at once, and `Figures` then
  take their time over them.
- `MapView` bakes the land in chunks. Each layer tells what it would draw of a tile with a number,
  so what has changed is baked again without anyone saying so.
- `Guide` is a list of lessons. Each tells from the game alone whether it is over, and what to do
  now: it does not follow what the player does, so it can not get out of step.
- `screens/` has a file for each screen. `Screens` puts all of them in layers.

Pictures and sounds are made by programs: `tools/Art.java` with `tools/Portraits.java` (which take
some minutes: `javac -d /tmp/art tools/*.java && java -cp /tmp/art Art assets/sprites
view/Sheet.scala assets/text/figures.txt`) and `tools/audio.py`. The title is written with DejaVu
Serif Bold, loaded with `renderer.loadFont`.

## Tests and tools

    bazel test //...
    bazel run //:selfplay -- 8         # games that play themselves
    bazel run //:capture -- /tmp/out   # pictures of every screen
    bazel run //:stress -- 80 small    # frame times of a vast world
    bazel build //:crosscheck && node game_js/check.mjs bazel-bin/crosscheck.js

`PlaySuite` plays by pointing at what is shown. One of its tests does nothing but what the guide
says, and has to get through all of it.

The headless tests and tools draw with Mesa on Linux, without a display.

## SGL

SGL is pinned to a commit in `MODULE.bazel`; to move it forward, change that commit. To build
against a local checkout of SGL instead, add this line to `.bazelrc.user`:

    common --override_module=sgl.bzl=/path/to/scala-game-library

## Credits

It began as a test of SGL on a game of the scope of [Unciv](https://github.com/yairm210/Unciv),
the open-source take on Civilization V: cities, a tree of science, rivals, and the long game
between them. It follows that genre with its own rules, world and art, and uses none of their code
or assets.

The code, and the pictures and sounds that it makes, are under the MIT license: see `LICENSE`.
DejaVu Serif keeps its own license, in `assets/fonts/DejaVu-LICENSE`. The banner and the
screenshots are of the game, drawn by `bazel run //:capture`.
