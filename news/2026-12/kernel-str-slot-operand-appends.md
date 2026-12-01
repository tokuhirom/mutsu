# Loop kernels append Ints, interpolations and Str variables to a Str slot

A loop kernel's append-only `Str` slot (ADR-19681) used to take only literal
appends (`$s ~= 'x'`). A loop that built a string from values ran in the
interpreter, paying `ConcatAssignLocal`'s gates on every append. The slot now
also takes:

- `$s ~= $i`: the `Int`'s decimal text, formatted by the same `IntDecimal`
  that `infix:<~>` uses. The kernel entry also checks that no user
  `^find_method` could stringify it differently.
- `$s ~= "k$i"` and `$s ~= "<$i>"`: literals around an `Int`, appended piece
  by piece without building the interpolated string.
- `$s ~= $sep`: another `Str` variable's text. An append whose text would
  compose with the text before it (a combining first character) declines and
  runs generically, because only a non-composing append can be undone exactly
  by a bail's truncation.

The helpers answer the buffer's new byte length, which becomes the slot's
kernel word, so a bailed iteration's appends are still cut off before the
generic rerun.

The `string-concat-mixed` loop (`$s ~= $i; $s ~= $sep; $s ~= "<$i>"`) now runs
as a single kernel. Its local `@section` went from ~3.2 ms to ~0.6-0.9 ms,
against Raku++ v5.9.0's ~1.0 ms (#19751).
