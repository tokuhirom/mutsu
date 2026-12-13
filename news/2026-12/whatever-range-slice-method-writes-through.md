# A WhateverCode-range slice handed to a method writes through

`@a[0..*-2].map({ $_ = $_ +| 0x20 })` now changes `@a`, as it does with a
literal range (`@a[0..2]`). A slice that a method receives is the List of the
selected elements' own cells; a range whose end is a WhateverCode was not
resolved against the array's length on that path, so the method got copies.
Algorithm::GooglePolylineEncoding encodes negative and multi-chunk numbers
that way and now passes.
