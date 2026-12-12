use Test;

# A `BEGIN` under the unit's top-level `no strict` runs at parse time, before
# that `no strict` statement has run. A method that mutates an undeclared
# array or hash in place still auto-declares the package variable there, as an
# assignment does (#21249, after #20717 for run time). Expected answers are
# rakudo 2026.11's.

plan 4;

no strict;

BEGIN { @a.push(3) }
is-deeply @a, [3], '.push in a parse-time BEGIN';

BEGIN { %h<k> = 1; %h.push(('j' => 2)) }
is-deeply %h, {j => 2, k => 1}, '.push on an undeclared hash';

BEGIN { @b.push(1) }
BEGIN { @b.push(2) }
is-deeply @b, [1, 2], 'a later BEGIN reaches the same variable';

is @OUR::b.elems, 2, 'the variable is the package one';
