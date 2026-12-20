use Test;

# A closure whose body names nothing of its creator (`*.WHICH`, `* * 2`,
# `-> $x { $x + 1 }`) is built without a captured env and shares one inline
# map plan across its closures (#22833). Each closure stays its own value and
# behaves as before.

plan 12;

my @a = 1, 2, 3;

is @a.map(* * 2).sum, 12, 'WhateverCode in .map';
is (1, 2).map(*.WHICH).join(','), 'Int|1,Int|2', '.WHICH WhateverCode over a List';
is @a.map(-> $x { $x + 1 }).join(','), '2,3,4', 'pointy block with no captures';

my @sums;
@sums.push(@a.map(* + $_).sum) for ^3;
is @sums.join(','), '6,9,12', 'a capturing WhateverCode still sees each topic';

sub doubled(@x) { @x.map(* * 2).list }
is doubled([1, 2]).join(','), '2,4', 'first call of a routine building the closure';
is doubled([5]).join(','), '10', 'second call of the same routine';

my @closures = (^2).map({ * + 1 });
ok !(@closures[0] === @closures[1]), 'two creations are distinct closures';
is @closures[1](41), 42, 'a kept closure is callable';
isa-ok @closures[0], WhateverCode, 'it is still a WhateverCode';

my $n = 0;
for ^3 { $n += (1, 2).map(* * 3).sum }
is $n, 27, 'the same site in a loop';

my @got = <ab cd>.map(*.match(/c/));
is ~$/, 'c', 'a .match in a WhateverCode still sets the outer $/';

is @a.grep(* > 1).elems, 2, 'grep with a capture-free WhateverCode';
