---
title: math
description: Mathematical constants.
---

```duckstruct nocheck
use math::{ pi }
```

`math` is a builtin module: `use math::...` means this one, not a `math.ds` of your own.

| Name | Is |
|---|---|
| `pi` | π, `3.141592653589793`: a circle's circumference divided by its diameter |

```duckstruct
use math::{ pi }

f area(r: number) = pi * r * r
print(area(2))   // 12.566370614359172
```

`pi` is a number known as the program is compiled, so `area(2)` above is worked out then,
as `2 * 3` would be.
