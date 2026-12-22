use Test;

# A WhateverCode or slot-only `.map` body runs without installing anything in
# the consuming frame; nested blocks, the caller's topic and an outer `$_`
# keep their meaning (#22833).

plan 10;

my @a = 1, 2, 3;
is @a.map(* ~ 'x').join(','), '1x,2x,3x', 'string WhateverCode';
is @a.map(* * 2).sum, 12, 'arithmetic WhateverCode';
is @a.map(*.map({ $_ }).join).join(','), '1,2,3', 'a block inside a WhateverCode is a block';
is (<a b>, <c d>).map(*.map({ $_ ~ '!' }).join).join(','), 'a!b!,c!d!', 'nested map in a WhateverCode';

{
    $_ = 9;
    is-deeply @a.map(* == $_).List, (False, False, False), 'a WhateverCode reading $_ compares with the outer topic';
    is @a.map(* ~ 'y').join, '1y2y3y', 'outer topic set, WhateverCode map';
    is $_, 9, 'the outer topic is left alone';
}

my $f = * + 10;
is-deeply @a.map($f).List, (11, 12, 13), 'a stored WhateverCode';
ok $f.WHAT ~~ WhateverCode, 'the stored callback is still a WhateverCode';

sub g(&c) { (1, 2).map(&c).join('-') }
is g(* ~ 'z'), '1z-2z', 'a WhateverCode passed into a routine';
