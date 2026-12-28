# The `ui` module

Status: built for [#46](https://github.com/jharrilim/duckstruct/issues/46): labels, buttons, checkboxes, radio buttons,
selects, menus, sliders, text inputs, text of several lines, images, columns and lists that scroll. The user docs are
`site/src/content/docs/docs/reference/ui.md`, and `examples/todo` is a whole program.

## Decisions

1. **Immediate, as egui is.** The program goes through its whole interface each frame, and what a widget
   does is an `if` beside it. There are no callbacks and no tree of widgets to keep in step with the
   program's own state.
2. **A `Ui` is a value, and each widget returns the next.** #46 sketched `ui.label("...")` changing `ui`
   where it is, which no Duckstruct value can do. A handle to something hidden could, as a `Window` is one,
   but then two uses of an old `ui` would each change the other. So:
   - what only draws returns a `Ui`, and chains: `ui.heading("To do").label("Nothing yet.")`;
   - what's used returns a pair: `let (ui, pressed) = ui.button("Add")`.

   A loop over widgets then carries a `ui` and the program's state together, so a loop's state can now be taken
   apart where it's named: `for t in items |(ui, list)| |(ui, list)| ...`.
3. **Rows and lists begin and end** (`begin_row`, `end_row`), rather than taking a function that fills them. It
   would have to return the `ui` and whatever else it changed. `gfx`'s clips are the same. One that's left
   open stops the program at `end`.
4. **Each widget goes through the frame's events itself,** in order, from the state it was in. So a click that goes
   down and up in one frame counts, and what's typed just after a click goes where the click put it. Only two
   things are shared: the widget that has the keyboard and the one the pointer's button went down on. Each
   widget says at the end whether it's still that one.
5. **A widget is known from frame to frame by its id:** a button's is its text, unless it's given one. A second
   use of an id in a frame has its place among them added, so two buttons called "Remove" work. That place
   changes when one before it goes, so the docs say to give those in a list ids.
6. **A frame that looks the same isn't drawn.** Widgets make a list of shapes, and `end` compares it with the
   last frame's. A window nobody's touching costs the widgets, and no pixels. A widget out of sight adds no shapes.
   In one that doesn't, only the rows of pixels that a changed shape is in are painted, over the last picture: a
   letter typed at 200% took 24 ms, and takes 5.
7. **It's over `window`,** and so is native and in a page. `begin` takes the window's events and `end` shows the picture. A
   test uses `Window::hidden`, `send` and `shown`, so there's no second way in for tests.
8. **What a list shows is a frame behind the wheel:** how far it can go is known only at its end. That's a 60th of a
   second.

9. **The clipboard is read and written at the frame's ends.** `begin` reads it only when a key in the frame pastes,
   and `end` writes what a widget copied. Between them it's a part of the `Ui`, as everything is, so what's cut from
   one text input can be pasted in another in the same frame, and a widget still changes nothing outside it.

10. **It's laid out in the window's units and drawn in its pixels.** So an interface is the same on every screen, and
    as sharp as each can show. At a scale such as 1.5 an edge would fall between two pixels, so the picture puts each
    at a whole one, and lines around things are measured from there, to be as thick on every side.

11. **A widget that changes something keeps nothing of it.** A checkbox, a slider and a text input are given how the
    program has it and return how it is after, so there's one copy, the program's. A slider returns a value outside its
    ends as it was given until someone moves it, so that showing a program's state never changes it. A step such as 0.1
    is counted in tenths, since adding up tenths gives 0.30000000000000004.

12. **What a text widget keeps is by its id, beside the program's text:** the caret, the steps for undoing, and how the
    text was cut into lines. A step is the whole text as it was, which strings make cheap to keep and hard to get wrong.
    When the program gives another text than was returned, the steps are of something else, and are dropped.
13. **A text area cuts only what's changed into lines.** It's kept as paragraphs, and those before and after the
    ones that changed are used again. So a letter typed in 200,000 characters costs about what it does in 1,000, unless
    they're one paragraph. It's scrolled by what scrolls a list, and draws the lines in sight.
14. **A place at a soft break is on the next line.** It's one place in the text and could be shown on either line.
    So End, and a click past the end, go to before the space the line was broken at.
15. **What's being composed is only in how a text widget looks.** Its text, its steps for undoing and what it returns don't have
    it until the input method is done. So a widget draws its text with that put in at the caret, and works on the text without it.
16. **The pointer's shape is the last thing said about it in a frame,** as focus is: each widget it's over, or whose button is held,
    says, and `end` tells the window only when it has another. A selection dragged out of a text input keeps the text cursor.
17. **An open list has the mouse and the keyboard to itself.** Widgets go through events in the order they're drawn, but a list is
    drawn last and has to have them first. So when one is open, `begin` sets aside what's done with either for it, and the other widgets,
    and the program, have a frame in which nothing was. What it draws is set aside too, and put after everything by `end`. The widget it belongs to
    says in each frame that it's still open, so one that's no longer there takes its list with it.
18. **A choice is by its place, and a menu's item by its text.** Which option is chosen is kept, and two may say the same, so it's a
    number, given and returned like a slider's. What a menu returns is acted on at once, and `"Save"` says more in a `match` than 1.
19. **Columns have shares of the room, which are given before what's in them.** Making each as wide as what's in it takes knowing that first,
    which is a frame late in an immediate interface, or a second pass.
20. **An image is kept at the size it's drawn,** as making one takes far longer than copying it: 3,000 by 2,400 pixels shown 1,000
    wide took 104 ms for each frame of scrolling, and takes 7 after the first. In JavaScript it's 15, and the first is 1.7 seconds. It's let go of once it's out of sight.
    An image is held against the last frame's by the bytes it is, not by what's in them, unless they're others.

21. **What a screen reader needs is said beside what's drawn** ([#286](https://github.com/jharrilim/duckstruct/issues/286)). Each widget adds a `Node` to the frame: what it
    is, its name, how it is and where, by the id it has already. `end` gives them to the window when they aren't the last frame's, with the keyboard as the next
    frame will have it. A real native window wants none, so nothing is made there. What's asked for comes as an event, which each widget handles where
    it handles a click: so it's in order with the rest, a slider keeps to its steps, and what a tool writes can be undone.
22. **A widget's name is the label before it, when it says nothing itself.** Most forms are written that way already, so
    they're read right without a word more. A `name` is for the rest. An image without one isn't mentioned, since "image" alone says nothing.
23. **An open list is said last, as it's drawn last,** and the keyboard is on the option that's lit. Radio buttons are one stop for Tab, and
    the keyboard is on the one that's chosen.
24. **The themes are measured.** `tests/programs/ui_themes.ds` works out how far each pair of colours that's seen together stands apart, by WCAG 2.2: 4.5 to 1 for hints, 3
    for the edge of a field and the line around what has the keyboard, and 7 for other text, and for all text in high contrast. Buttons in the light and dark themes are told by their text, which
    WCAG allows, and in high contrast by an `outline`. Its `accent` is a middle blue, as that stands out from both the black and the white next to it, where yellow on black would be lost beside white.

25. **A program asks for the user's theme.** `Theme::preferred(win)` picks one by what `window` says, and `set_theme` puts it on, before each frame if it's to follow the system. An
    interface doesn't do that by itself, as many have colours of their own beside the theme's. Turning keeps all else there is: lines are cut again when the size of text has changed, and
    all is painted again when the background has.

15. **The caret goes by what `unicode` calls characters and words,** and is put where `font` says each is on the line. So
    a line that goes both ways needs nothing here but filling more than one stretch of what's selected. Left and right go by
    the paragraph: in one from right to left, left goes on.

## Speed

Natively, with a button and a label in each row, in a window of 640 by 480 (December 2026):

| Rows | A frame that's the same | One that's scrolled |
| --- | --- | --- |
| 10 | 0.04 ms | 0.15 ms |
| 100 | 0.3 ms | 0.3 ms |
| 1,000 | 3 ms | 3 to 4 ms |
| 10,000 | 58 ms | 60 ms |

Shaping each row's text again in every frame made that ten times as much, so `Ui` keeps how wide each text was in the
last frame, and the lines of a label.

So a list of a few thousand rows is as much as fits in a frame. `examples/todo` takes 0 to 1% of a processor when
it's left alone.

A text area that fills the window, in a paragraph for each 100 characters, at 100% and at 200%:

| Characters | The same | A letter typed | One that's scrolled |
| --- | --- | --- | --- |
| 1,000 | 0.07 ms | 3 to 5 ms | |
| 10,000 | 0.09 ms | 3 to 5 ms | 7 to 10 ms |
| 200,000 | 0.7 ms | 6 to 10 ms | 25 to 30 ms |

100,000 in one paragraph take 140 to 180 ms for each letter, since all of it is shaped again. Most of the rest is filling the letters' outlines, which keeping
their pictures would save.

In JavaScript, a letter typed in `examples/todo` at 200% takes 21 ms, for 3 natively, in Node and a window that's only in
memory.

What's said for screen readers takes 0.4 to 0.7 ms more for 100 of the rows above, in a page of Chromium, in a frame that's the same, and 4 to 5 ms for 1,000. Scrolling
100 rows takes no longer, and 1,000 takes 46 ms, for 25 without it.

## Tests

- `tests/programs/ui.ds`: each widget, with the mouse and the keyboard, in hidden windows; `ui_text_area.ds`: several lines, undoing,
  and that painting only what's changed comes to the same; `ui_scripts.ds`: accents, words, and Arabic; `ui_unended_row.ds` and
  `ui_slider_ends.ds` stop the program.
- `tests/programs/ui_choices.ds`: radio buttons, selects, menus, columns and images; `ui_past_columns.ds` stops the program.
- `tests/programs/ui_themes.ds`: how far the themes' colours stand apart.
- `tests/programs/ui_preferences.ds`: the theme for each of the user's preferences, and that turning to another while a window is open comes to the same as starting with it.
- `tests/programs/ui_described.ds`: what each widget is said to be, what each does when it's asked, open lists, and what's out of sight.
- `examples/todo` has its own.
- By hand, with SDL 3.4.22 on a virtual X11 display, with `xdotool`: `examples/todo`, typed into, scrolled, selected
  in, resized, and left alone; and text copied, cut and pasted between it and `xclip`. Not on a real screen, nor on macOS.
- By hand, in a page of Chromium at 200%: the same list with a font it fetched, typed into, cut from, pasted into and clicked. And a menu dragged through, and a select, radio buttons
  and an image in columns, by the mouse and the keyboard.
- By hand, with what Chromium tells screen readers (its accessibility tree): every widget, pressed, slid and typed into by way of its element, an input method, and a text put
  right by a script. Not with a screen reader, nor in Firefox or Safari.

## Later

- Menus in menus, and one of the right button's, for copying and pasting.
- Scrolling while a selection is dragged past the edge, and keeping the letters' pictures.
- Going from right to left as a whole, with the buttons and boxes turned round too, for a program in Arabic or Hebrew.
- Lists that only go through the rows in sight.
- Screen readers natively: a package over AccessKit, or each system's own interface, by what `window` has for one. `examples/screen-reader` is a trial of the first, on Linux.
- With a screen reader: finding widgets by touch on a phone, a list as a list, and saying a slider's value as the program would, "50%" say.
- Knowing natively whether the user wants more contrast or larger text (see window.md).
- Doing without the picture in a page: its own elements.
