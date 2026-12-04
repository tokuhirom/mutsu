# A Range slice of a `Blob` reads its `AT-POS` row

`$blob[1..2]` is a slice of `AT-POS` reads, one per index the range names. The
VM made each read through `try_compiled_method_or_interpret`. That entry runs a
user class's compiled method, but it asks no method-table row. A built-in
positional instance such as a `Blob` or `Buf` therefore fell to the by-name
dispatcher once per index. A plain `$blob.AT-POS($i)` call does not do that,
because the method op asks the table first.

This is the code digest modules run (Digest::SHA2's block loop). In the
slow-path survey (#20195) it was the bulk of the `AT-POS` traffic reaching
`try_compiled_method_or_interpret`'s by-name tail: 35,152 calls.

The slice now asks `try_native_method` for each index first. It uses the same
row the method op answers from. When user code overrides `AT-POS`, and for a
user class, the read still takes the compiled-method entry.

`$b[8..23].sum` on a 64-byte `Blob`, run 5,000 times, went from 0.22 s to
0.036 s in a release build.
