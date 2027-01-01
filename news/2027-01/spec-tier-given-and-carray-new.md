# `do given` over types is compiled again, and `CArray[num64].new` decides its call once

Two changes of the end of December had made existing programs slower.

- A sub or method whose value is a `do given $x { when T { ... } ... }` runs in the specializing tier again.
  The op that lets a block take a `succeed` of the code it calls had kept such bodies out of it.
- `.new` on a type object with a role mixed in (`CArray[num64].new`) planned the call anew each time,
  for a cache that never keeps `.new`.
