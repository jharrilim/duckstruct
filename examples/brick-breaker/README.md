# Brick breaker

Break every brick with the ball, and keep it off the floor with the paddle. There are three levels, and three lives.

## Play it

It needs a `ds` built with `cargo build --release --features llvm`, and
[SDL 3](../../site/src/content/docs/docs/reference/window.md#sdl), which on a Mac is `brew install sdl3`. From this
directory:

```bash
ds run
```

Or in a web page, which needs neither. Build it for one, and start a server, as a browser loads modules only from there:

```bash
ds compile --target js
```

```bash
python3 -m http.server 8000 --directory output/js
```

It's at `http://localhost:8000`.

| | |
| --- | --- |
| Move the paddle | The mouse, the arrow keys, A and D, or a gamepad's left stick |
| Launch the ball, and go on | Space, Enter, a click, or a gamepad's lower button (A, or Cross) |
| Pause | P, a gamepad's Start, or going to another window |
| Mute | M |
| Quit | Esc |

The paddle sends the ball the way of the end it hits, and a little faster each time. Red bricks are worth the most and
blue ones the least. A silver one has to be hit twice.

## Give it to someone

`ds compile` makes the program, `output/llvm/brick-breaker`. In a folder with SDL's library beside it (`libSDL3.so.0`,
or `libSDL3.0.dylib` on a Mac), it runs on a machine that has neither Duckstruct nor SDL. What `ds compile --target js` puts in
`output/js` is a whole site.

## How it's made

- **`game.ds`** has the rules: what's where, and what it's like a 240th of a second later. A step takes a game and
  returns the next, and knows nothing of windows or drawing.
- **`levels.ds`** has the levels, drawn with letters. A new one is a few more lines there.
- **`drawing.ds`** makes a picture of a game, as large as fits in the window.
- **`letters.ds`** has the letters it's written with, made of squares.
- **`sounds.ds`** makes the sounds, from waves, and says which is heard as one game becomes the next.
- **`playing.ds`** is one frame: it reads the keys, the mouse and gamepads, takes as many steps as time has passed for, plays
  what's heard of them, and shows the picture. So the game goes at the same speed on any screen.
- **`main.ds`** opens the window and goes round.
- **`public/index.html`** is the page it's in, on the web. The program is the same one.

## Test it

```bash
ds test
```

The tests need no screen, no speakers and no SDL. One plays all three levels to the end. Those of `playing.ds` press keys and move
the mouse in a window that's only in memory.
