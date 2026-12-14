use Test;

plan 8;

# A block whose own `$_` is an `is raw` parameter (the single-`*`
# WhateverCode's placeholder, or an explicit `-> $_ is raw`) binds the
# caller's container, as a raw parameter of any other name does.

my $x = 1;
my $c = -> $_ is raw { $_ += 1 };
$c($x);
is $x, 2, 'a write through a raw $_ parameter reaches the variable';

my $id = -> $_ is raw { $_ =:= $x };
ok $id($x), 'the raw $_ parameter is the caller variable';

my $y = 3;
(* += 1)($y);
(*++)($y);
is $y, 5, 'single-* WhateverCode writes reach the variable';

ok (* =:= $y)($y), 'single-* WhateverCode sees the caller container';

# The variable keeps the write for later reads in the same scope.
my $z = 10;
for ^3 { (* += 1)($z) }
is $z, 13, 'repeated calls in a loop accumulate';

# A sigilless parameter relays its caller's container.
my $w = 1;
sub relay(\v) { (* += 10)(v) }
relay($w);
is $w, 11, 'through a sigilless parameter';

# The topic of a `for` over an array is the element container.
my @a = 1, 2;
for @a { (*++)($_) }
is-deeply @a, [2, 3], 'through a for topic';

# A read-only WhateverCode still leaves its argument alone.
my $r = 5;
is (* + 1)($r), 6, 'a read-only WhateverCode does not bind the container';
