# `$=data` holds the text of the `=data` blocks

`$=data` was not set. It is now a `Hashray`, as in Rakudo: `$=data[0]` is the
text of the first `=data` block without a key, `$=data<name>` that of the block
with `:key<name>`, and `for $=data` goes through the blocks without a key. A
RakuDoc variable that does not exist (`$=foo`, `@=data`) is refused at compile
time (#24238).
