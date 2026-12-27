# Pairs and ranges below `[ ; ]`, and smaller fixes

A pair in an array was read as a one-entry hash by a further dimension, and a
range as one value:

```raku
my @a = (a => 1), (b => 2);
say @a[0;0];       # a => 1 (was (Any))
say @a[*;*];       # (a => 1 b => 2) (was (1 2))
say (1..4)[*;0];   # (1 2 3 4) (was (1..4))
```

`*-1` and `0..*` were measured on the first row for the adverbs. With rows of
different lengths, `:delete` left elements in place or took a wrong one:

```raku
my @r = [1, 2], [3];
say @r[*;*-1]:delete;    # (2 3) (was (2 Nil))
say @r;                  # [[1] []] (was [[1] [3]])
```

The adverbs also find the elements of a `Seq`, a range and a buffer:
`(1..3)[*;0]:k` was empty.

- The key of `.antipairs` and `.antipair` is the value itself, no longer
  `$[1, 2]`.
- `so(1, 2)` and `not(|@a)` refuse any number of arguments but one.
- `Nil.ACCEPTS($x)` answers `True` or `False`. It was `Nil`.
- `push` and `append` on a `Map` throw `X::Multi::NoMatch`, as `unshift` does.
- `.Slip.of` answers `Mu`.
