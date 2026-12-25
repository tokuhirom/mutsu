# `.rotor` gaps, `.squish` callbacks, ranges in `min` and `max`

- `.rotor` steps as Rakudo does when a gap goes back over a whole list
  (`(^6).rotor(3 => -3, 2 => 1)`), and reads a cycle that may not end only as
  far as it needs (`(0..*).rotor(1..*)`, a `gather` of sizes).
- `.squish(:as, :with)` runs a callback as an element is read, once. It ran
  them all in the call, and again for `.iterator`.
- `min` and `max` order a Range by its ends, not by its text:
  `[min] -5..43, -700` is `-700`.
- A Rat or Date that a routine handed back finds its element in an object hash
  (`%h{same($v)} = 2; %h{1.5}` was missing).
- `.raku` of an object hash writes `$(...)` around object hashes it holds, at
  every depth.
- `.permutations.elems` and `.combinations($k).elems` are computed, not counted.
- `pick(5, |@none)` and `roll(3, |@none)` are empty lists, `first($matcher)`
  is `Nil`, `.head("2")` takes a string count, and `classify-list` refuses an
  endless list held by a `$`.
