# A `$` scalar bound to a subscript skips the by-name alias bookkeeping

`my $x := @a[$i]` compiles the subscript to the element's own promoted cell,
wrapped under a per-site `__mutsu_bind_index_ref_N` tag so the store sees a
bind. The tag names no variable, yet the store treated it as a named source:
on every bind it wrote an env alias entry pointing at the tag, probed the
tag's readonly marker, walked its alias chain and removed the previous
iteration's alias again. The cell already is the binding, so a `$`-sigil
bind of a cell now drops the tag before that bookkeeping. Sigilless terms
keep it, because they are read back by name and their alias entry is what
marks the name as bound.

A loop of `my Str $c := @ch[1]` went from 1.92G to 1.23G instructions per
100k binds (callgrind), and the untyped bind from 1.37 µs to 0.79 µs. The
pattern is the inner loop of the bundled Text::CSV's `parse`
(`my Str $chunk := @ch[$i]`).
