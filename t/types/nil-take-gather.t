use Test;

plan 3;

my @scalar = gather { Nil.take };
is @scalar.raku, '[Any]', 'Nil.take adds the Nil item to a gather';

my @hyper = gather { (Nil,)».take };
is @hyper.raku, '[Any]', 'a hyper take includes its Nil leaf';

my @mixed = gather { (Nil, 2)».take };
is @mixed.raku, '[Any, 2]', 'hyper take keeps Nil and defined leaves in order';
