use Test;

# `$v += *` makes a WhateverCode of the whole assignment, also as a statement,
# and assigns nothing until it is called (#24627).

plan 7;

{
    my $v = 5;
    $v += *;
    is $v, 5, 'a statement stores nothing';
}
{
    my $v = 5;
    my $code = ($v += *);
    isa-ok $code, WhateverCode, 'the value is a WhateverCode';
    $code(3);
    is $v, 8, '... that assigns when it is called';
}
{
    my $v = 5;
    $v ~= *-1;
    is $v, 5, 'an operand that is a WhateverCode itself';
}
{
    my $v;
    $v //= *-1;
    is $v(3), 2, 'a short-circuit operator stores its operand';
}
{
    my $v = 7;
    $v mod= *;
    is $v, 7, 'an operator that is a word';
}
is-deeply (5 ^^ *), Nil, '^^ does not curry';
