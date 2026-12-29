---
title: usb
description: Using a USB device directly, by control, bulk and interrupt transfers.
tableOfContents:
  maxHeadingLevel: 4
---

USB devices, used directly: a gadget with a protocol of its own, such as a programmer, a measuring instrument, a radio or a board you made.
What the data means is the device's own, and its maker's to say.

```duckstruct nocheck
use usb::{ devices, open, Device }
```

**Backends:** native only, on Linux and macOS. See [Targets](../../cli/#targets). It needs nothing installed. The system may
[have to be told](#being-allowed) that a program can use a device. If the device is a button pad, a dial or anything else that speaks HID,
[`hid`](../hid/) is simpler and doesn't take it from the system.

A device has **interfaces**, one for each thing it does, and those have **endpoints**, each of which data goes to or comes from. A program
[opens](#open) the device, [claims](#deviceclaim) an interface, and then [reads](#deviceread) from its endpoints and
[writes](#devicewrite) to them. An endpoint's address is usually written in hex, and those from `0x80` on are the ones that are read from.

```duckstruct nocheck
use usb::{ open }

let meter = open(0x1209, 0x0001).await?
meter.claim().await?
meter.write(0x02, b"MEASURE\n").await?
print(meter.read(0x81).await?.to_text_lossy())   // e.g. 21.4 C
meter.close()
```

Everything that's waited for goes on by itself, so a program can read from one endpoint while it writes to another. To wait no longer than
some time, use [`within`](../time/#within).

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
| [`Endpoint`](#endpoint) | Where data goes to a device, or comes from it. |
| [`EndpointKind`](#endpointkind) | How an endpoint's data goes. |
| [`Interface`](#interface) | One of the things a device does. |
| [`Recipient`](#recipient) | What of a device a control transfer is for. |
| [`RequestKind`](#requestkind) | Who says what a control transfer's request means. |
| [`Sent`](#sent) | What a hidden device was sent. |
| [`UsbError`](#usberror) | Why a device couldn't be used. |

## Functions

### `devices`

```duckstruct nocheck
f devices(): Task<[DeviceInfo]>
```

Returns the devices that are connected. It lists those that the program isn't allowed to open, and the hubs that others are plugged into, too.

```duckstruct nocheck
use usb::{ devices }

for d in devices().await { print("${d.maker} ${d.name}: ${d.interfaces.length()} interfaces") }
```

### `open`

```duckstruct nocheck
f open(vendor: i32, product: i32): Task<Result<Device, UsbError>>
```

Opens the first connected device with these numbers. They're the maker's number and the product's, often written in hex as `1209:0001`:
that's `open(0x1209, 0x0001)`. To choose among several, use [`devices`](#devices) and [`DeviceInfo.open`](#deviceinfoopen).

**Errors:** those of [`DeviceInfo.open`](#deviceinfoopen), and `UsbError::Gone` when there's none with these numbers.

## Types

### `Device`

```duckstruct nocheck
pub opaque struct Device
```

An open device. Copies of it are the same one. It's open until [`close`](#deviceclose), or the program ends.

It can't be given to another [thread](../thread/): send what it reads instead.

#### `Device.answer`

```duckstruct nocheck
f answer(self, request: i32, data: bytes): boolean
```

Sets what a [hidden](#devicehidden) device answers [`control_in`](#devicecontrol_in) with, for this request from now on. Returns whether
it did.

**Stops the program** when `request` isn't from 0 to 255.

#### `Device.arrive`

```duckstruct nocheck
f arrive(self, endpoint: i32, data: bytes): boolean
```

Says that `data` came from an endpoint of a [hidden](#devicehidden) device. Returns whether it did: `false` for a real device, and for one
that's closed or taken out.

**Stops the program** when `endpoint` isn't from 0 to 255.

#### `Device.claim`

```duckstruct nocheck
f claim(self, interface: i32 = 0, force: boolean = false): Task<Result<boolean, UsbError>>
```

Takes an interface for this program, which reading and writing need. Returns `true`, or why it couldn't. With `force`, it's taken from
the system's driver if one has it: a disk's files or a keyboard's keys then don't work until it's [released](#devicerelease). See
[Drivers](#drivers).

**Errors:** `UsbError::Busy` when a driver or another program has it, and when there's no such interface, or the device is gone or closed.
**Stops the program** when `interface` isn't from 0 to 255.

#### `Device.clear_halt`

```duckstruct nocheck
f clear_halt(self, endpoint: i32): Task<Result<boolean, UsbError>>
```

Has an endpoint that stalled go on. Returns `true`, or why it couldn't. A device stalls an endpoint to refuse what it was sent, and
each transfer after that is `UsbError::Stalled` until this.

**Errors:** when its interface isn't claimed, there's no such endpoint, or the device is gone or closed.

#### `Device.close`

```duckstruct nocheck
f close(self): boolean
```

Closes the device, and releases its interfaces. Returns whether it was open. What goes on with it ends with `UsbError::Closed`.

#### `Device.control_in`

```duckstruct nocheck
f control_in(
  self, request: i32, length: i32, value: i32 = 0, index: i32 = 0,
  kind: RequestKind = RequestKind::Vendor, to: Recipient = Recipient::Device,
): Task<Result<bytes, UsbError>>
```

Asks the device for up to `length` bytes, by a control transfer. The device can send fewer. `request`, `value` and `index` are for its
documentation to say, where they're often called `bRequest`, `wValue` and `wIndex`. No interface has to be claimed, unless it's for one.

**Errors:** `UsbError::Stalled` when the device doesn't know the request, and when it's gone or closed.
**Stops the program** when `request` isn't from 0 to 255, or `length`, `value` or `index` isn't from 0 to 65535.

```duckstruct nocheck
use usb::{ open, RequestKind }

let device = open(0x1209, 0x0001).await?
// Every device answers this one of the standard's: its descriptor, of 18 bytes.
print(device.control_in(6, 18, value=0x100, kind=RequestKind::Standard).await?.to_hex())
```

#### `Device.control_out`

```duckstruct nocheck
f control_out(
  self, request: i32, data: bytes = b"", value: i32 = 0, index: i32 = 0,
  kind: RequestKind = RequestKind::Vendor, to: Recipient = Recipient::Device,
): Task<Result<boolean, UsbError>>
```

Tells the device something, by a control transfer. Returns `true`, or why it couldn't. The arguments are as those of
[`control_in`](#devicecontrol_in), with the `data` that's sent.

**Errors:** `UsbError::Stalled` when the device refuses it, and when it's gone or closed.
**Stops the program** when `request` isn't from 0 to 255, or `value`, `index` or how long `data` is isn't from 0 to 65535.

#### `Device::hidden`

```duckstruct nocheck
f hidden(name: string = "a hidden device", vendor: i32 = 0, product: i32 = 0, interfaces: [Interface] = []): Device
```

Returns a device that's only in memory, for tests. [`arrive`](#devicearrive) says what it sent, [`answer`](#deviceanswer) what it
answers, and [`sent`](#devicesent) returns what it was sent. It has the endpoints that `interfaces` say, which are claimed as a
real one's are.

```duckstruct
use usb::{ Device, Endpoint, EndpointKind, Interface }

let ends = [
  Endpoint { address: 0x81, kind: EndpointKind::Bulk, size: 64 },
  Endpoint { address: 0x02, kind: EndpointKind::Bulk, size: 64 },
]
let meter = Device::hidden("A meter", interfaces=[Interface { number: 0, endpoints: ends }])
print(meter.claim().await)                  // Result::Ok { value: true }
print(meter.write(0x02, b"MEASURE").await)  // Result::Ok { value: true }
print(for s in meter.sent().await { s.data })   // [b"MEASURE"]
meter.arrive(0x81, b"21.4 C")
print(meter.read(0x81).await)               // Result::Ok { value: b"21.4 C" }
```

#### `Device.info`

```duckstruct nocheck
f info(self): DeviceInfo
```

Returns what the device says of itself.

#### `Device.read`

```duckstruct nocheck
f read(self, endpoint: i32, length: i32 = 0): Task<Result<bytes, UsbError>>
```

Waits for what comes from an endpoint. It's over when the device has sent `length` bytes, or a packet that isn't full, so it can return
fewer, or none. Without a `length`, it's one packet's worth. Several reads of an endpoint can wait at once, and get what comes in turn:
that's how to keep up with a fast device.

A `length` that isn't a multiple of the endpoint's [`size`](#endpoint) fails when the device sends more in a packet than is left. Giving up on a
read, with [`within`](../time/#within) say, loses nothing: what it had already is for the next one.

**Errors:** `UsbError::Stalled`, and when the endpoint's interface isn't claimed, there's no such endpoint to read from, it's
[isochronous](#endpointkind), or the device is gone or closed. A device that's taken out can first be said to be out of reach, as
`UsbError::Failed`.
**Stops the program** when `length` isn't from 0 to 262144.

#### `Device.release`

```duckstruct nocheck
f release(self, interface: i32 = 0): Task<Result<boolean, UsbError>>
```

Lets a claimed interface go. Returns `true`, or why it couldn't. Reads of its endpoints that wait end with an error. If it was taken from a
driver, on Linux the driver has it back.

**Errors:** when it isn't claimed, or the device is gone or closed.
**Stops the program** when `interface` isn't from 0 to 255.

#### `Device.sent`

```duckstruct nocheck
f sent(self): Task<[Sent]>
```

Returns what a [hidden](#devicehidden) device was sent since the last call. For a real device there's nothing.

#### `Device.set_alternate`

```duckstruct nocheck
f set_alternate(self, interface: i32, alternate: i32): Task<Result<boolean, UsbError>>
```

Has a claimed interface take another of its forms. Returns `true`, or why it couldn't. The forms are those in
[`DeviceInfo.interfaces`](#deviceinfo) with the same `number`, and it starts in 0.

**Errors:** when the interface isn't claimed or has no such form, or the device is gone or closed.
**Stops the program** when `interface` or `alternate` isn't from 0 to 255.

#### `Device.unplug`

```duckstruct nocheck
f unplug(self): boolean
```

Takes a [hidden](#devicehidden) device out. Returns whether it did.

#### `Device.write`

```duckstruct nocheck
f write(self, endpoint: i32, data: bytes): Task<Result<boolean, UsbError>>
```

Sends `data` to an endpoint, and waits until the device has all of it. Returns `true`, or why it couldn't. `data` can be of any length.
When it's a multiple of the endpoint's [`size`](#endpoint), some devices only know that it's over by an empty packet after it: that's
`write(endpoint, b"")`.

Giving up on it stops what hasn't been sent yet.

**Errors:** `UsbError::Stalled` when the device refuses it, and when the endpoint's interface isn't claimed, there's no such endpoint to write
to, or the device is gone or closed.

### `DeviceInfo`

```duckstruct nocheck
pub struct DeviceInfo {
  path: string,             // where the system has it while it's connected: "/dev/bus/usb/001/002", say
  vendor: i32,              // the maker's number
  product: i32,             // and the maker's for the product
  name: string,             // "" when it doesn't say, as for `maker` and `serial`
  maker: string,
  serial: string,
  class: i32,               // what it is, or 0 when its interfaces say it
  configuration: i32,       // the number of the configuration it's in
  interfaces: [Interface],  // and that one's interfaces
}
```

A device that's connected.

#### `DeviceInfo.open`

```duckstruct nocheck
f open(self): Task<Result<Device, UsbError>>
```

Opens the device.

**Errors:** when the program [isn't allowed to](#being-allowed) use it, or it's been taken out.

### `Endpoint`

```duckstruct nocheck
pub struct Endpoint {
  address: i32,
  kind: EndpointKind,
  size: i32,           // the most bytes in a packet
}
```

Where data goes to a device, or comes from it.

#### `Endpoint.is_in`

```duckstruct nocheck
f is_in(self): boolean
```

Returns whether data comes from it, which is when its address is 128 (`0x80`) or more.

### `EndpointKind`

```duckstruct nocheck
pub enum EndpointKind { Control, Isochronous, Bulk, Interrupt }
```

How an endpoint's data goes. `Bulk` is for much of it, as fast as there's room for, and `Interrupt` for a little, often. They're read and written alike.
`Isochronous` is for sound and video, where late data is dropped: this module can't use those.

### `Interface`

```duckstruct nocheck
pub struct Interface {
  number: i32,
  alternate: i32 = 0,     // which of its forms this is
  class: i32 = 255,       // what it does, by the USB standard's numbers: 255 is the maker's own
  subclass: i32 = 0,
  protocol: i32 = 0,
  endpoints: [Endpoint],
}
```

One of the things a device does. The numbers for `class` are in the standard's list of
[class codes](https://www.usb.org/defined-class-codes): 3 is HID, and 8 a disk.

### `Recipient`

```duckstruct nocheck
pub enum Recipient { Device, Interface, Endpoint, Other }
```

What of a device a control transfer is for. For an interface or an endpoint, `index` is its number.

### `RequestKind`

```duckstruct nocheck
pub enum RequestKind { Standard, Class, Vendor }
```

Who says what a control transfer's request means. That's the USB standard, the standard for a class of devices, or the maker.

### `Sent`

```duckstruct nocheck
pub struct Sent { endpoint: i32, request: i32, value: i32, index: i32, data: bytes }
```

What a hidden device was sent. `endpoint` is 0 for what [`control_out`](#devicecontrol_out) sent, and only then are `request`, `value` and `index` set.
A long `write` is in several parts.

### `UsbError`

```duckstruct nocheck
pub enum UsbError {
  Gone { device: string },                    // there's none like it, or it's been taken out
  Denied { device: string },                  // the system doesn't let this program use it
  Busy { device: string },                    // a driver or another program has the interface
  Stalled { device: string },                 // the device refused it
  Closed { device: string },                  // it was closed
  Failed { device: string, reason: string },
}
```

Why a device couldn't be used. `device` is its name. `message()` says it in words, such as `not allowed to use Meter`.

## Notes

### Being allowed

- **Linux:** a device is a file such as `/dev/bus/usb/001/002`, which often only `root` can write to. A rule for `udev` lets who's logged in
  use it: put this line in `/etc/udev/rules.d/70-my-gadget.rules`, with the device's numbers in small hex letters, and plug it in again.

  ```text
  SUBSYSTEM=="usb", ATTRS{idVendor}=="1209", ATTRS{idProduct}=="0001", TAG+="uaccess"
  ```

- **macOS:** a device that no driver has needs nothing.

### Drivers

The system has drivers for the usual kinds of devices, such as disks, keyboards and serial adapters, and an interface that one has is `UsbError::Busy`.

- **Linux:** `claim(force=true)` takes it from the driver, which has it back after [`release`](#devicerelease) or [`close`](#deviceclose).
  A program that ends without either leaves it without a driver until it's plugged in again.
- **macOS:** `force` asks the driver to let go, and most of the system's don't.

### In a page

A page can't use this module. Some browsers have the same for pages, which [`browser`](../browser-apis/) declares: `navigator.usb`.

## See also

- [`hid`](../hid/): button pads, dials and other gadgets that speak HID.
- [`bytes`](../bytes/): taking apart what a device sends.
