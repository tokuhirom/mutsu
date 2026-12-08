use Test;

plan 4;

# A pointy block or WhateverCode is a block, not a routine: a match inside it
# sets the enclosing scope's `$/` (roast S02-types/whatever.t).

{
    my $f = -> $x { "foo" ~~ /o+/ };
    $f(1);
    is ~$/, 'oo', 'a pointy block with a parameter sets the outer $/';
}

{
    my $w = * ~~ /b+/;
    $w('abbc');
    is ~$/, 'bb', 'a WhateverCode sets the outer $/';
}

{
    my $s = sub ($x) { "foo" ~~ /o+/; 1 };
    "zz" ~~ /z/;
    $s(1);
    is ~$/, 'z', 'a sub keeps its own $/';
}

{
    my $m = -> { "foo" ~~ /f/ };
    $m();
    is ~$/, 'f', 'a parameterless pointy block still shares $/';
}
