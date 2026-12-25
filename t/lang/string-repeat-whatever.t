use Test;

# `"a" x *` primes as every other infix does; only `xx` takes a bare `*` as a
# value (#23819).

plan 7;

{
    my $x = "a" x *;
    isa-ok $x, WhateverCode, '"a" x * is a WhateverCode';
    is $x(3), 'aaa', 'which repeats';
    is $x.gist, '"a" x *', 'and shows its source';
    is ("a" x * x *)(2, 3), 'aaaaaa', 'two of them take two arguments';
    is ("a" x * ~ "b")(2), 'aab', 'inside a larger expression';
    is (* x 2)("a"), 'aa', '* on the left';
    is ("a" xx *).head(3), <a a a>, 'xx * repeats without end';
}
