# Core methods refuse the arguments rakudo refuses, on more invocants

- A method of an enum value (`Less.contains(*-1)`) and of a type object
  (`Int.combinations("l")`, `Str.uniprops("Lu")`) dies when no candidate takes
  the argument. It answered something made up before.
- `Date.new(*-1)`, `Date.new-from-daycount("5")`, `$date.later(*-1)` and
  `$datetime.in-timezone(*-1)` die. They gave a date of the year 0 or the date
  itself before.
- `(1, 2).AT-POS(*-1)` and `(1, 2).tree("l")` die.
- `classify` and `categorize` throw a `Failure` that their block returns. It
  became the key of a bucket before.
- `$path.parent("1")` finds no candidate, and `$path.gist(2)` names the
  candidates instead of "No native method".
- `Bool.match("o")` matches the empty string, with a warning, not `(Bool)`.

(#25096)
