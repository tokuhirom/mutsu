# Failures, type checks and traits: more of what rakudo does

- `use fatal` and `try` throw the Failure a condition or a value reads. A failed
  type check that got a Failure reports the earlier failure first, a sunk one
  prints the frames of its `fail`, and the text of a failed check has rakudo's
  hint about typed arrays and hashes.
- `my Int $i; $i = @a` and `$i = %h` are type-checked. They used to store the
  array or hash, also through an `is rw` parameter, a `:=` alias, an attribute
  and an `our` or `state` variable.
- `for @a.pairs.reverse { … }` (and `.sort`, `.kv.reverse`) leaves `@a` alone. It
  used to replace the elements of `@a` with the pairs.
- `my %h is Hash[Int]` and `is Hash[Num, Str]` declare a typed hash. A store into
  a constant Map is refused with rakudo's message, for a nested key too.
- A role that one trait handler mixed into a routine is no longer handed to the
  next routine with a trait, whose wrapper `&name(…)` then skipped.
- `return` in an `EVAL` returns from the routine the block around the `EVAL` is
  written in, and is an error when no routine encloses that block.
- A trait written twice on a routine or a parameter is a warning that names it.
- `.raku` of a pair, hash or capture writes `"k-5" => 1`, since `:k-5(1)` is not a
  colonpair.
- `do repeat { … } while …` collects the values of its body.

Part of #23524, #23529 and #23533.
