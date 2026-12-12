use Test;

# A store through `subbuf-rw` unboxes its element count to a native int, as
# rakudo's does: a Callable count dies instead of being read as 0, which
# made the store an insertion (#21229). The read form still resolves it.

plan 7;

my $b = Buf.new(1, 2, 3, 4);

throws-like { $b.subbuf-rw(1, *-2) = Buf.new(7) }, X::AdHoc,
    message => 'This type cannot unbox to a native integer: P6opaque, WhateverCode',
    'method form with a WhateverCode count dies';
throws-like { $b.subbuf-rw(1, -> $x { 1 }) = Buf.new(7) }, X::AdHoc,
    message => 'This type cannot unbox to a native integer: P6opaque, Block',
    'method form with a block count dies';
throws-like { subbuf-rw($b, 1, *-2) = Buf.new(7) }, X::AdHoc,
    message => 'This type cannot unbox to a native integer: P6opaque, WhateverCode',
    'routine form with a WhateverCode count dies';
is-deeply $b, Buf.new(1, 2, 3, 4), 'the refused stores left the buffer alone';

is-deeply $b.subbuf-rw(1, *-1), Buf.new(2, 3, 4), 'the read form resolves a Callable end';

$b.subbuf-rw(1, 2) = Buf.new(9);
is-deeply $b, Buf.new(1, 9, 4), 'an Int count still replaces the window';
$b.subbuf-rw(1) = Buf.new(5);
is-deeply $b, Buf.new(1, 5), 'no count still replaces the tail';
