use v6;
use Test;

# `Parameter.constraint_list` holds the code object of a `where` clause: the
# written closure, or a block that matches its topic (#24644).

plan 13;

sub clause(&code) { &code.signature.params[0].constraint_list[0] }

my $type = clause sub ($a where Int) { };
isa-ok $type, Block, 'a type becomes a block';
is-deeply $type(3), True, '... that accepts';
is-deeply $type('a'), False, '... and refuses';
is $type.signature.gist, '(;; Mu $_? is raw = OUTER::<$_>)', '... with the topic as its parameter';

my $regex = clause sub ($a where /x/) { };
is-deeply $regex('axb'), True, 'a regex answers a Bool';
is-deeply $regex('b'), False, '... also when it does not match';

my $range = clause sub ($a where 1..5) { };
is-deeply ($range(3), $range(7)), (True, False), 'a range';

my $curried = clause sub ($a where * > 1) { };
isa-ok $curried, WhateverCode, 'a curried expression stays a WhateverCode';
is-deeply ($curried(3), $curried(1)), (True, False), '... which can be called';

my $block = clause sub ($a where { $_ %% 2 }) { };
isa-ok $block, Block, 'a written block';
is-deeply ($block(4), $block(3)), (True, False), '... is the constraint itself';

my $pointy = clause sub ($a where -> $n { $n > 2 }) { };
is $pointy.signature.gist, '($n)', 'a pointy block keeps its signature';
is-deeply ($pointy(3), $pointy(2)), (True, False), '... and can be called';
