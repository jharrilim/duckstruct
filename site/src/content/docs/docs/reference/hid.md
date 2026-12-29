---
title: hid
description: Using input devices and USB or Bluetooth gadgets directly, by the reports they send and take.
tableOfContents:
  maxHeadingLevel: 4
---

Devices that speak HID, used directly: keyboards, mice and gamepads, and most gadgets with a USB plug or over Bluetooth
that aren't a disk, a sound card or a network card, such as button pads, dials, card readers, scales and lights. They send reports of a few
bytes, and take them. What the bytes mean is the device's own, and its maker's to say.

```duckstruct nocheck
use hid::{ devices, open, Device }
```

**Backends:** native only, on Linux and macOS. See [Targets](../../cli/#targets). It needs nothing installed. The system may
[have to be told](#being-allowed) that a program can use a device. For the keys, mouse and gamepads of a program with a window, use
[`window`](../window/), which needs none of this.

[`devices`](#devices) lists what's connected, and [`open`](#open) opens a device by its maker's number and its own. Then
[`read`](#deviceread) waits for what it sends.

```duckstruct nocheck
use hid::{ devices, open }

for device in devices().await { print("${device.name}: ${device.vendor} ${device.product}") }

let pad = open(0x1209, 0x5dc).await?
while true {
  let report = pad.read().await?
  print(report.data.to_hex())
}
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`devices`](#devices) | Returns the devices that are connected. |
| [`open`](#open) | Opens the first connected device with these numbers. |

### Types

| Name | Description |
| --- | --- |
| [`Device`](#device) | An open device. |
| [`DeviceInfo`](#deviceinfo) | A device that's connected. |
| [`HidError`](#hiderror) | Why a device couldn't be used. |
| [`Report`](#report) | What a device sent, or was sent. |
| [`Usage`](#usage) | What something is for, by the numbers of the USB standard. |

## Functions

### `devices`

```duckstruct nocheck
f devices(): Task<[DeviceInfo]>
```

Returns the devices that are connected. It lists those that the program isn't allowed to open, too. A gadget that's several things,
a keyboard with a dial say, can be there more than once with the same numbers: [`usages`](#deviceinfo) tells them apart.

```duckstruct nocheck
use hid::{ devices }

for device in devices().await where device.is_for(1, 6) { print(device.name) }   // e.g. "Logitech USB Keyboard"
```

### `open`

```duckstruct nocheck
f open(vendor: i32, product: i32): Task<Result<Device, HidError>>
```

Opens the first connected device with these numbers. The maker's number and the product's are often written in hex, as
`1209:05dc`: that's `open(0x1209, 0x5dc)`. To choose among several, use [`devices`](#devices) and
[`DeviceInfo.open`](#deviceinfoopen).

**Errors:** those of [`DeviceInfo.open`](#deviceinfoopen), and `HidError::Gone` when there's none with these numbers.

## Types

### `Device`

```duckstruct nocheck
pub opaque struct Device
```

An open device. Copies of it are the same one. It's open until [`close`](#deviceclose), or the program ends. Other programs, and the
system itself, get what it sends too: opening a keyboard doesn't stop it from typing.

It can't be given to another [thread](../thread/): send what it reads instead.

#### `Device.arrive`

```duckstruct nocheck
f arrive(self, data: bytes, id: i32 = 0): boolean
```

Says that a [hidden](#devicehidden) device sent a report. Returns whether it did: `false` for a real device, and for one that's closed or
taken out.

**Stops the program** when `id` isn't from 0 to 255.

#### `Device.close`

```duckstruct nocheck
f close(self): boolean
```

Closes the device. Returns whether it was open. A [`read`](#deviceread) that waits ends with `HidError::Closed`, and reports that
nothing had read are gone.

#### `Device.feature`

```duckstruct nocheck
f feature(self, id: i32 = 0): Task<Result<Report, HidError>>
```

Asks the device for one of its features. Features are reports about the device itself, such as its settings, that it only sends when it's
asked. `id` is the feature's number, or 0 when the device doesn't number its reports.

**Errors:** when the device has no such feature, is gone, or is closed.
**Stops the program** when `id` isn't from 0 to 255.

#### `Device::hidden`

```duckstruct nocheck
f hidden(name: string = "a hidden device", vendor: i32 = 0, product: i32 = 0, descriptor: bytes = b""): Device
```

Returns a device that's only in memory, for tests. [`arrive`](#devicearrive) says what it sent, and [`sent`](#devicesent) returns
what it was sent. A feature that's set is what [`feature`](#devicefeature) returns after. With a `descriptor` that numbers its reports,
so does it.

```duckstruct
use hid::{ Device }

let pad = Device::hidden("A pad")
pad.arrive(b"\x01\x80")
print(pad.read().await)        // Result::Ok { value: Report { id: 0, data: b"\x01\x80" } }
print(pad.write(b"on").await)  // Result::Ok { value: true }
print(pad.sent().await)        // [Report { id: 0, data: b"on" }]
```

#### `Device.info`

```duckstruct nocheck
f info(self): DeviceInfo
```

Returns what the device says of itself.

#### `Device.read`

```duckstruct nocheck
f read(self): Task<Result<Report, HidError>>
```

Waits for the device's next report. Those that came since it was opened are read first, in order: [up to 1024](#how-many-are-kept)
of them. Giving up on it, with [`within`](../time/#within) say, loses no report.

**Errors:** `HidError::Gone` once the device has been taken out and what it had sent is read, and `HidError::Closed`.

```duckstruct
use hid::{ Device }
use time::{ within }

let pad = Device::hidden()
print(within(10, pad.read()).await)   // Result::Err { error: TookTooLong { ms: 10 } }
```

#### `Device.sent`

```duckstruct nocheck
f sent(self): Task<[Report]>
```

Returns the reports that a [hidden](#devicehidden) device was sent since the last call. For a real device there are none.

#### `Device.set_feature`

```duckstruct nocheck
f set_feature(self, data: bytes, id: i32 = 0): Task<Result<boolean, HidError>>
```

Sets one of the device's [features](#devicefeature). Returns `true`, or why it couldn't.

**Errors:** when the device has no such feature or refuses the data, is gone, or is closed.
**Stops the program** when `id` isn't from 0 to 255.

#### `Device.unplug`

```duckstruct nocheck
f unplug(self): boolean
```

Takes a [hidden](#devicehidden) device out. Returns whether it did.

#### `Device.waiting`

```duckstruct nocheck
f waiting(self): Task<Result<[Report], HidError>>
```

Returns the reports that have come and that nothing has read, without waiting for more. It's for a program with a loop of its own,
that draws a frame each time round.

**Errors:** those of [`read`](#deviceread), once there are no reports left.

#### `Device.write`

```duckstruct nocheck
f write(self, data: bytes, id: i32 = 0): Task<Result<boolean, HidError>>
```

Sends the device a report. Returns `true`, or why it couldn't. `id` is the report's number, or 0 when the device doesn't number its reports: it isn't part of `data`. Many devices
want a report's full length, with zeros after what's used.

**Errors:** when the device takes no reports or refuses this one, is gone, or is closed.
**Stops the program** when `id` isn't from 0 to 255.

### `DeviceInfo`

```duckstruct nocheck
pub struct DeviceInfo {
  path: string,       // where the system has it while it's connected: "/dev/hidraw0", say
  vendor: i32,        // the maker's number
  product: i32,       // and the maker's for the product
  name: string,       // "" when it doesn't say, as for `serial`
  serial: string,
  usages: [Usage],    // what it's for: one for each kind of thing it is
  descriptor: bytes,  // what it says of its own reports, as the standard has it
}
```

A device that's connected.

#### `DeviceInfo.is_for`

```duckstruct nocheck
f is_for(self, page: i32, usage: i32): boolean
```

Returns whether the device is for this [usage](#usage). `is_for(1, 6)` is for a keyboard.

#### `DeviceInfo.open`

```duckstruct nocheck
f open(self): Task<Result<Device, HidError>>
```

Opens the device.

**Errors:** when the program [isn't allowed to](#being-allowed) use it, another program has it for itself, or it's been taken out.

### `HidError`

```duckstruct nocheck
pub enum HidError {
  Gone { device: string },                    // there's none like it, or it's been taken out
  Denied { device: string },                  // the system doesn't let this program use it
  Busy { device: string },                    // another program has it for itself
  Closed { device: string },                  // it was closed
  Failed { device: string, reason: string },
}
```

Why a device couldn't be used. `device` is its name. `message()` says it in words, such as `not allowed to use Pad`.

### `Report`

```duckstruct nocheck
pub struct Report { id: i32, data: bytes }
```

What a device sent, or was sent. `id` is the report's number, for a device that numbers them because it has several kinds, or 0. It isn't
part of `data`.

### `Usage`

```duckstruct nocheck
pub struct Usage { page: i32, id: i32 }
```

What something is for, by the numbers of the USB standard. They're in its
[HID Usage Tables](https://www.usb.org/hid). Some of page 1, the usual one, are 2 for a mouse, 4 for a
joystick, 5 for a gamepad and 6 for a keyboard. Pages from 65280 are the makers' own.

## Notes

### Being allowed

- **Linux:** a device is a file such as `/dev/hidraw0`, which often only `root` can use. A rule for `udev` lets who's logged in
  use it: put this line in `/etc/udev/rules.d/70-my-gadget.rules`, with the device's numbers in small hex letters, and plug it in again.

  ```text
  KERNEL=="hidraw*", ATTRS{idVendor}=="1209", ATTRS{idProduct}=="05dc", TAG+="uaccess"
  ```

- **macOS:** to open a keyboard, the program (or the terminal it runs in) must be allowed in System Settings, under Privacy & Security, Input
  Monitoring. Most other gadgets need nothing.

### How many are kept

Reports are taken from the device as they come, whatever the program does. The 1024 newest that nothing has read are kept, and older ones are dropped.

### In a page

A page can't use this module. Some browsers have the same for pages, which [`browser`](../browser-apis/) declares: `navigator.hid`.

## See also

- [`usb`](../usb/): transfers of any kind, for a gadget that doesn't speak HID.
- [`window`](../window/): keys, the mouse, touch and gamepads, for a program with a window.
- [`bytes`](../bytes/): taking a report apart.
