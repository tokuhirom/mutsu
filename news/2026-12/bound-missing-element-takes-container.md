# An Array assigned to a bound element that did not exist

`my $q := %h<n>; $q = @v` lost the store when `%h<n>` did not exist yet; it now
makes the entry, which shares the Array with `@v`. The same goes for elements
of an Array, nested entries, `\q` and `is rw` parameters.

Also fixed: `temp %h<a> = @a` and `let` no longer change `@a` when the block
ends, `%h<n><m> = @a.head` stores a copy rather than a link to the element, and
a chained read of an Array that holds itself no longer overflows the stack.
