# HID: using a device directly

Status: built, natively for Linux and macOS: listing devices, reading reports, sending them, and features. Part of
[#51](https://github.com/jharrilim/duckstruct/issues/51); gamepads are in `window`, and raw USB transfers aren't built. Run on Linux only
so far, against a kernel's own drivers with an emulated mouse and keyboard and a made-up gadget. No real device has been tried. The macOS
part has never been run: only its types are checked, against declarations of IOKit's. The user docs are `site/src/content/docs/docs/reference/hid.md`.

## Goal

A program can use the gadgets that a system has no better interface for: button pads, dials, card readers, scales, lights. Most of
them speak HID, so that no system needs a driver for them. It's a module of the standard library, as files and sockets are, and not a
package: it's the system's own interface to a kind of hardware every computer has.

## Decisions

### 1. Reports are bytes

A report's meaning is the device's own. Its descriptor says how its bytes are split, but seldom what a maker's own parts mean, and a program for a
gadget knows the bytes from its documentation. So `read` gives bytes, `descriptor` is there for a program that wants all of it, and the module takes from it
only what every program needs:

- `usages`, each outermost collection's, by which a program finds a gamepad, or the right one of a gadget's several parts.
- Whether reports are numbered. The system puts the number before a report only if they are, and nothing else tells those two
  apart. `Report.id` is that number, so `data` always starts where the documentation says.
- How long each feature is, as a device can refuse to be asked for another length.

It's read by Duckstruct code in `hid.ds`, so the C code passes bytes on and can't be broken by a bad descriptor.

### 2. The systems' own interfaces, and no library

On Linux it's `/dev/hidraw*`, with `/sys/class/hidraw` for the list, and on macOS IOKit, which is part of the system. `hidapi`, the usual
library, is a layer over the same two, and would have to be installed or built in. What it adds is mostly Windows, which has no native backend here.

`libusb` can use HID devices too, but it takes the device from the system's driver: a keyboard would stop typing.

### 3. A thread for each open device

IOKit gives reports to a run loop, which holds its thread, and Linux drops those over 64 that nobody has read. So an open device has a thread that does
nothing but take reports into a queue, of 1024 at most. The loop is told once when a task waits, by the letters that helper threads use
(`ds_loop_post`), so a mouse that moves a thousand times a second doesn't wake a program that isn't reading.

What can take a while (listing, opening, sending, features) is a job for a helper thread, as `file`'s are. It's one of its own: a device that doesn't
answer for five seconds holds up no file.

### 4. `read` waits, and `waiting` doesn't

A tool waits for a report, and a game asks what has come at each frame. Both take from one queue, so a program can do either. A
`read` that's given up on is taken out of the line of those who wait, before any report is its, so none is lost.

### 5. Hidden devices, for tests

`Device::hidden` is a device in memory, as `window`'s and `audio`'s hidden ones are: a program's own code can be tested with no gadget, on a machine that has
none. A read of one keeps no program running, as nothing but the program itself can end it.

### 6. Not in a page

WebHID is in some browsers only, and has the person choose the device in a window of the browser's, after a click: there's no list, nor opening by
number. A module over both would be the smaller of them. `browser` declares WebHID.

## Tests

- `tests/programs/hid_hidden.ds`: hidden devices, giving up, taking out, closing, and descriptors that make no sense.
- `hid_uses_devices` in `tests/programs.rs`: the Linux part, with `tests/hid/hidraw.c` in place of the kernel's devices, and again with
  the thread and address sanitizers.

## Not built

- Raw USB transfers, for gadgets that aren't HID.
- Being told when a device is plugged in. `devices()` can be asked again.
- Splitting a report by its descriptor.
