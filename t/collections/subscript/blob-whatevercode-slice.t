use Test;

# A WhateverCode subscript that names a slice resolves against a Blob/Buf's
# length, as it does on an Array (#21011).

plan 9;

my $b = Blob.new(1, 2, 3, 4, 5);
is-deeply $b[*-2], 4, 'a single from-the-end index';
is-deeply $b[1..*-2], (2, 3, 4), 'a Range with a WhateverCode end';
is-deeply $b[1..^*-1], (2, 3, 4), 'an end-exclusive Range with a WhateverCode end';
is-deeply $b[*-3..*-1], (3, 4, 5), 'a Range with WhateverCode on both ends';
is-deeply $b[^*], (1, 2, 3, 4, 5), '^* names every index';
is-deeply $b[1, *-1], (2, 5), 'a WhateverCode among a list of indices';
is-deeply $b[(1, *-1)], (2, 5), 'the same list parenthesized';

my $buf = Buf.new(10, 20, 30, 40);
is-deeply $buf[1..*-2], (20, 30), 'a Buf too';

is-deeply "xexax".encode[1..*-2].rotor(6, :partial), ((101, 120, 97),),
    'Digest::BubbleBabble: the fingerprint body between the x markers';
