use Test;

# `subbuf-rw` coerces its start (`.Numeric` for the method, `.Int` for the
# routine), so a `WhateverCode` start has no candidate, unlike `subbuf`'s
# `&From` (#20726). A `Callable` element count is still an end index.

plan 7;

my $b = Buf.new(1, 2, 3, 4);

throws-like { $b.subbuf-rw(*-1) }, X::Multi::NoMatch,
    message => /'Numeric(WhateverCode:D: )'/,
    'the method refuses a WhateverCode start';
throws-like { subbuf-rw($b, *-1) }, X::Multi::NoMatch,
    message => /'Int(WhateverCode:D: )'/,
    'the routine refuses a WhateverCode start';
throws-like { $b.subbuf-rw(*-1) = Buf.new(7) }, X::Multi::NoMatch,
    'an assignment through the method refuses it too';
throws-like { subbuf-rw($b, *-1) = Buf.new(7) }, X::Multi::NoMatch,
    'an assignment through the routine refuses it too';
is-deeply $b, Buf.new(1, 2, 3, 4), 'the refused stores left the buffer alone';

is-deeply $b.subbuf-rw(1, *-1), Buf.new(2, 3, 4), 'a WhateverCode end is still an end index';
is-deeply $b.subbuf(*-1), Buf.new(4), 'subbuf keeps its &From candidate';
