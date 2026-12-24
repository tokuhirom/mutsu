# Regex matches agree with Rakudo in a dozen more places

The regex differences that RakuLaws found (#23498, #23500) are fixed:

- `/\c[65]/`, `/\C[65]/` and `/\c65/` name a character by its decimal code
  point; they matched an empty string before.
- `<-[a d..e] +[c e] -[a..b] +[a]>` adds and takes away from left to right also
  when the first part is negative.
- `:i` and `:m` hold from where they are written: in `/:i ab :!i C/` only `ab`
  ignores case. The last switch used to decide for the whole sequence.
- `m:m:g/a/` finds matches that touch when marked characters come before them.
- `<:NumericValue(…)>` and `<:bc<…>>` read the same tables `.uniprop` does.
- `<at(1)>` captures as `at`, and `<x=.at(1)>` works.
- `$١` is `$1`, in code and in strings.
- `$0 === $/[0]` is True.
- `:nth(2,4...*)` takes a sequence without an end, and `("a","b"...*) ~~ /c/`
  reads one only as far as the first match.
- A match in a bare block is seen after the block when it is the first one of
  the routine.
- `$/` holds the list of a `:g` match as one item, so `for $/ { … }` runs once.
- `Match.raku` counts characters, not code points, and quotes a capture name
  such as `"GB::a"`.
- From 6.e on `.parse`, `.subparse` and `.parsefile` leave `$/` alone.
