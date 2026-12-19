use Test;
plan 5;
role Words {
    proto token num {*}
    token num:sym<one> { <sym> }
    token TOP { <num>+ % ' ' }
}
role Extra { token num:sym<two> { <sym> } }
grammar G does Words {}
ok G.parse('one one'), 'class composition: proto dispatches';
nok G.parse('two'), 'class composition: no extra candidate';
my $m1 = G.new but Extra;
ok $m1.parse('one two'), 'mixin 1 sees the base proto and its own candidate';
my $m2 = G.new but Extra;
ok $m2.parse('two one two'), 'mixin 2 too';
grammar H does Words { token num:sym<three> { <sym> } }
ok H.parse('three one'), 'second composition of the role';
