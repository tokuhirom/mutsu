use Test;

# #20147: rakudo's `infix:<cmp>` declares `(Real:D $a, \b)`, `(\a, Real:D $b)`,
# `(Code:D $a, \b)` and `(\a, Code:D $b)`, so a Real against a Code object
# binds two of them equally narrowly: X::Multi::Ambiguous. `min`, `max` and
# `minmax` compare with `cmp` and raise it too. Checked against rakudo.

plan 14;

throws-like { 3 cmp { $_ } }, X::Multi::Ambiguous, 'an Int against a Block';
throws-like { { $_ } cmp 3 }, X::Multi::Ambiguous, 'a Block against an Int';
throws-like { 1.5 cmp { $_ } }, X::Multi::Ambiguous, 'a Rat against a Block';
throws-like { 3 cmp &say }, X::Multi::Ambiguous, 'an Int against a Sub';
throws-like { min { $_ }, 3, 1, 2 }, X::Multi::Ambiguous, 'min with a Block among the values';
throws-like { max 3, { $_ } }, X::Multi::Ambiguous, 'max with a Block among the values';
throws-like { minmax { $_ }, 3, 1, 2 }, X::Multi::Ambiguous, 'minmax with a Block among the values';
throws-like { min(3, { $_ }) }, X::Multi::Ambiguous, 'the two-argument min';
throws-like { 3 min { $_ } }, X::Multi::Ambiguous, 'the infix min';
throws-like { { $_ } max 3 }, X::Multi::Ambiguous, 'the infix max';

my $message = (try { 3 cmp { $_ } }) // $!.message;
is $message.lines[0], "Ambiguous call to 'infix:<cmp>(Int, Block)'; these signatures all match:",
    'the message names the call';
ok $message.contains('(Real:D $a, \\b)') && $message.contains('(\\a, Code:D $b)'),
    '... and the tied candidates';

is ('a' cmp { $_ }), More, 'a Str against a Block is not ambiguous';
is (3 cmp 4), Less, 'two Ints compare';
