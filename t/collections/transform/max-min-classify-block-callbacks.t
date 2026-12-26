use Test;

# Blocks handed to built-ins that call them once per element or comparison.
# Every shape runs often enough to take each call path.

plan 55;

my @kv = (a => 3), (b => 9), (c => 5);
my $k = 2;

for ^2 {
    is-deeply @kv.max({ .value }), (b => 9), '.max by a topic block';
    is-deeply @kv.min({ .value }), (a => 3), '.min by a topic block';
    is-deeply @kv.max(*.value), (b => 9), '.max by a WhateverCode';
    is-deeply @kv.max(-> $p { $p.value * $k }), (b => 9), '.max by a pointy block over an outer variable';
    is-deeply @kv.max(-> (:$key, :$value) { -$value }), (a => 3), '.max by a destructuring block';
    is-deeply @kv.max({ $^a.value <=> $^b.value }), (b => 9), '.max by a comparator';
    is-deeply @kv.minmax({ .value }).bounds, ((a => 3), (b => 9)), '.minmax by a block';
    is-deeply (1 .. 9).unique(as => { $_ % 3 }).List, (1, 2, 3), '.unique(:as)';
    is-deeply (1 .. 9).unique(as => * % 3).List, (1, 2, 3), '.unique(:as) with a WhateverCode';
    is-deeply (1, 1, 2, 4, 5).squish(as => { $_ div $k }).List, (1, 2, 4), '.squish(:as)';
    is-deeply (1, 2, 3, 12).unique(with => { $^a % 10 == $^b % 10 }).List, (1, 2, 3), '.unique(:with)';
    is-deeply (1 .. 6).classify({ $_ %% $k ?? 'even' !! 'odd' }).map({ .key => .value.elems }).sort.List,
        (even => 3, odd => 3), '.classify';
    is-deeply (1 .. 6).classify(* %% 2, as => { $_ * 10 }){True}, [20, 40, 60], '.classify(:as)';
    is-deeply (1 .. 4).categorize({ $_, $_ * 2 }).keys.sort.List, (1, 2, 3, 4, 6, 8), '.categorize';
    is (1 .. 5).reduce({ $^a * 10 + $^b }), 12345, '.reduce';
    is-deeply (1 .. 4).produce({ $^a + $^b }).List, (1, 3, 6, 10), '.produce';
    is-deeply (3, 1, 2).sort({ -$_ }).List, (3, 2, 1), '.sort by a key';
    is-deeply <a b c>.pairs.toggle({ .key < 2 }).elems, 2, '.toggle';
}

{
    my $calls = 0;
    @kv.max({ $calls++; .value });
    ok $calls >= 3, 'a block that counts its calls';
    my @seen;
    (1, 2, 3).unique(as => { @seen.push: $_; $_ });
    is-deeply @seen, [1, 2, 3], 'or records its topic';
}
{
    $_ = 'outer';
    @kv.max({ .value });
    is $_, 'outer', 'the topic of the caller is untouched';
}
{
    my &by = sub ($p) { $p.value };
    &by.wrap(-> |c { -callsame() });
    is-deeply @kv.max(&by), (a => 3), 'a wrapped sub runs its wrapper';
}
{
    sub f { @kv.max({ return 'left' }); 'not reached' }
    is f(), 'left', 'return in the block leaves the routine';
}
throws-like { @kv.max({ die 'in the block' }) }, X::AdHoc, message => 'in the block', 'an exception in the block';
{
    my $last;
    (1, 2, 3).classify({ $last = $_ });
    is $last, 3, 'a block that ends in a store';
    is-deeply (1, 2, 3).classify({ $last = $_ }).keys.sort.List, (1, 2, 3), 'answers the value stored';
}
{
    my %best;
    %best{.key} = .value for @kv;
    is %best.max({ .value }).key, 'b', '.max over a Hash';
    is-deeply %best.sort({ -.value }).map({ .key }).List, <b c a>, '.sort over a Hash';
}
{
    my @objs = (class { has $.n; method score { $.n * 2 } }.new(n => $_) for 4, 7, 1);
    is @objs.max({ .score }).n, 7, 'a block that calls a method of the element';
    is @objs.min(*.score).n, 1, 'and a WhateverCode that does';
}
{
    my multi pick(Int $x) { $x } 
    my multi pick(Str $x) { $x.chars }
    is (3, 'abcdef', 5).max(&pick), 'abcdef', 'a multi as the block';
}
{
    my @w = 'x', Any, 'y';
    is-deeply @w.classify({ .defined }){False}.elems, 1, 'an undefined element';
    is (1, 5, 3).max({ my $y = $_ * 2; $y }), 5, 'a block with a declaration';
}

is-deeply ((a => 1), (a => 1), (b => 2)).unique(as => { $_ }).List, ((a => 1), (b => 2)), 'a block that answers the Pair it got';
is-deeply @kv.max({ $_ }), (c => 5), '.max by the Pair itself';
is-deeply @kv.map({ $_ }).List, @kv.List, '.map of it';
is-deeply @kv.classify({ $_ }).keys.sort.List, @kv.sort.List, 'and .classify';
