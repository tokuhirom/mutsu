use Test;

# A block shares `$/` with the scope around it, also when the regex it matches
# comes out of a variable.

plan 6;

my $rx = /(\d)/;
{
    my $f = * ~~ $rx;
    $f('a5');
    is ~$/, '5', 'a WhateverCode';
    is ~$0, '5', 'its captures';
}
{
    my &f = -> $x { $x ~~ $rx };
    f('b6');
    is ~$/, '6', 'a pointy block';
}
given 'c7' {
    when * ~~ $rx { is ~$0, '7', 'a WhateverCode as a `when` condition' }
}
given 'c8' {
    when { $_ ~~ $rx } { is ~$0, '8', 'a block as a `when` condition' }
}
{
    'd9' ~~ /\d/;
    sub f($x) { $x ~~ $rx }
    f('e1');
    is ~$/, '9', 'a routine has its own $/';
}
