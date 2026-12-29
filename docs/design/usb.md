# USB: transfers to and from a device

Status: built, natively for Linux and macOS: listing devices, claiming interfaces, and control, bulk and interrupt transfers. The last part of
[#51](https://github.com/jharrilim/duckstruct/issues/51), after gamepads (in `window`) and [HID](hid.md). Run on Linux only so far, with a kernel's own USB
and an emulator's devices: a serial adapter, a disk and a keyboard. No real device has been tried. The macOS part has never been
run: only its types are checked, against declarations of IOKit's. The user docs are `site/src/content/docs/docs/reference/usb.md`.

## Goal

A program can use a gadget that has a protocol of its own: a programmer, an instrument, a radio, a board someone made. What a driver would do is done by
the program.

## Decisions

### 1. The systems' own interfaces, and no library

On Linux it's `/dev/bus/usb`, whose `ioctl`s `libusb` uses too, with `/sys/bus/usb/devices` for the list, and on macOS IOKit's `IOUSBLib`. Both start a transfer and
say later that it's over, which is what's needed here, so `libusb` would add something to install, and a loop of its own to run beside ours. Its source is
where the ways round macOS's habits are from.

### 2. A transfer is a task

Every call that waits is a `Task`, and the program goes on. So there are no timeouts to pass: `within` gives up on any of them, and the transfer is stopped. There
are no callbacks and no transfer objects to fill in and submit again, as in `libusb`. To keep a fast endpoint busy, a program has several reads
wait at once.

An open device has a thread, which hears from the system what's over and posts it to the loop, as `hid`'s does. What can take a while
(listing, opening, claiming) is a job for the helper thread that `hid` uses.

### 3. Who waits and what's under way are apart

Giving up on a read could lose data: the system may have some for it already. So an endpoint has a line of tasks that wait, and a queue of what has come, and there's a transfer
under way for each task. Whatever comes goes to the first in line, whichever transfer it was for. When a task gives up, its transfer is stopped, and what
that had is the next task's.

It also makes macOS right, where only all of an endpoint's transfers can be stopped: those whose tasks still wait are started again.

### 4. An interface is claimed by the program

Linux claims one by itself when it's first used, and says in the kernel's log that it shouldn't have to. Here it's an error, on both systems and with hidden devices, so that a program that works
on one works on the others. Taking one from a driver is asked for by name (`force`), as it can be someone's keyboard.

On Linux the driver has it back at `release` and `close`, which `libusb` leaves to the program. A program that's killed can't do that.

### 5. Descriptors are read in Duckstruct

The C code gives the module a device's descriptors as they are, and `usb.ds` makes `interfaces` of them, for the configuration that the device is in. When one's
opened they're read again, and it's an error when it's another device by now: a path is used again by the next that's plugged in.

### 6. `read` and `write` for both kinds

A bulk and an interrupt endpoint differ in how the bus treats them, and in nothing that a program does. The endpoint says which it is.

### 7. Hidden devices, for tests

`Device::hidden` is a device in memory with the endpoints that a test says, as `hid`'s. It answers a request with what it's told to, and refuses others.

## Tests

- `tests/programs/usb_hidden.ds`: hidden devices.
- `usb_uses_devices` in `tests/programs.rs`: the Linux part, with `tests/usb/usbfs.c` in place of the kernel's devices, and again with the thread and address
  sanitizers.

## Not built

- Isochronous transfers, for sound and video.
- Resetting a device, and choosing its configuration. On macOS a reset takes the device away and brings another, so a program couldn't do the same on both.
- Being told when a device is plugged in. `devices()` can be asked again.
- `hid`'s and `usb`'s in a page: `browser` declares WebHID and WebUSB.
