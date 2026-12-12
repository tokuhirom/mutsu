use Test;

# A range operator whose endpoint is a parenthesized WhateverCode composes
# it into a larger WhateverCode, as `^(*-1)` does in rakudo.
# ML::TriesWithFrequencies' `make` slices `@chars[^(*- 1)]`.

plan 12;

my @c = <b a r>;

isa-ok ^(*-1), WhateverCode, '^(*-1) is a WhateverCode';
is-deeply @c[^(*-1)], ('b', 'a'), '@c[^(*-1)] drops the last element';
is-deeply @c[^(*- 1)].reverse, ('a', 'b'), 'reversed slice of ^(*- 1)';

isa-ok 0..^(*-1), WhateverCode, '0..^(*-1) is a WhateverCode';
isa-ok 1..(*-1), WhateverCode, '1..(*-1) is a WhateverCode';
isa-ok (*-2)..(*-1), WhateverCode, '(*-2)..(*-1) is a WhateverCode';
is-deeply @c[1..(*-1)], ('a', 'r'), '@c[1..(*-1)]';
is-deeply (1..(*-1))(5), 1..4, 'calling 1..(*-1) builds the range';

# A bare `*` endpoint still builds a Range.
isa-ok 1..*, Range, '1..* stays a Range';
isa-ok ^*, WhateverCode, '^* is a WhateverCode';
is-deeply @c[^*], ('b', 'a', 'r'), '@c[^*]';
isa-ok 1..*-1, WhateverCode, '1..*-1 is a WhateverCode';
