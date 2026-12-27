# A `Seq.new($iterator)` nothing has read is no longer empty

A `Seq` made from an iterator, and what `.squish(:as)` answers, looked empty to
code that did not call a method on it first. Operators, core routines,
subscripts with adverbs and `@` parameters now see its elements (#25057):

```raku
sub two { Seq.new((1, 2).iterator) }
say two() + 1;             # 3 (was 1)
say sort two();            # (1 2) (was ())
say two()[*]:kv;           # (0 1 1 2)
say two() ... 5;           # (1 2 3 4 5) (died)
sub f(@a) { @a.elems }
say f(two());              # 2 (was 0)
```

`head(2, $seq)`, `skip`, `pairs`, `kv`, `keys`, `unique`, `squish`,
`repeated`, `produce` and `cache` read an iterator or a `gather` only as far as
their result is read, so they answer on one that never ends. `$seq eqv 3` reads
nothing.

Two more fixes came with it:

- `.grep` keeps an element when the block answers any true value:
  `(1, 2).grep(* + 1)` was empty.
- `Array.new((1, 2).Seq, 3)` and `Array.new(1..2, 3)` hold two elements. One of
  several arguments is no longer taken apart.
