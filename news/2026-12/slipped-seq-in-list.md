# A list reads a slipped map or grep on demand

In `my $list = (0, |$seq, 9)` the list now takes the iterator of an unread
map or grep without running its callback. Reading the prefix leaves the
callback alone, and indexing into the sequence runs it only as far as
needed. The list caches those results. A finite List checks for a lazy tail
by reading the rest when asked for `.is-lazy` (#24307).
