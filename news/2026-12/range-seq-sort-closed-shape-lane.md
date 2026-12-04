# `Range.sort` and `Seq.sort` skip the by-name dispatcher

Rakudo's `Seq` declares `sort`, and a `Range` sorts through `Any.sort`
(`self.list.sort`). The method table carries both as owner-only interpreter
rows (`any_interp_twins`). A shape lookup does not reach such rows, so in the
VM `(1..3).sort` and `$seq.sort` fell through to the general tail of
`try_compiled_method_or_interpret`. There the by-name dispatcher walked the
receiver's MRO to find the same row. The slow-path survey (#20195) counted
`sort` reaching that tail from 599 files.

A `Range` or `Seq` receiver now calls `dispatch_sort_method` directly, the one
routine those rows run, unless user code overrides `sort` on its type. A
`Seq`'s consumption, a key or a comparator argument and the result type stay
as they were.

`(5...1).sort` and `(3..1).sort`, run 20,000 times, went from 0.27 s to 0.15 s
in a release build.

A divergence found on the way, `(1..3).sort(:k)` returning indices where
rakudo ignores `:k`, is older than this change and is filed as #20219.
