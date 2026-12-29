# Slices of native arrays, flags in regexes, and file handles

Bugs found by comparing 10,796 generated programs with Rakudo.

**Native arrays.** A slice of a native array (`@a[^2]`, `@a[@i]`) is a new
native array, also when it is bound to a name: a write to it no longer reaches
the array it was taken from.

**Files.** `.lines.tail` and `.words.tail` of a path or a handle answer the end
of the file (they were `Nil`), a negative limit of `$path.lines` means no limit,
and the lines of a handle kept in an array are shown by `.raku`. `:exclusive`
without `:create` opens a file that exists, `.write` refuses what is not a
`Blob`, `.out-buffer` reports the sizes of Rakudo, and `X::IO::Lock` has a
`lock-type`.

**Text and regexes.** A flag (two regional indicators) is one character in a
regex, and the width and the precision of `%s` count characters. A letter
with several combining marks is a word character for `<|w>`, `«` and `»`.
`<:nv(1..9)>` takes a range. A capital sigma at the end of a word becomes `ς` in
`.wordcase` and `.tclc` too.

**Errors and rendering.** `~<` and `~>` report `X::NYI`, `X::Adverb` names a
hash slice as a slice, `[Array[Int]].raku` keeps its comma, `.raku` of a `Match`
escapes its text, and `"@y»[]"` is interpolated.
