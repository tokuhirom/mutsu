use Test;

plan 6;

grammar G {
    token TOP { <t>+ }
    proto token t {*}
    token t:sym<a> { 'a' }
    token t:sym<ab> { 'ab' }
}

ok G.parse('aab'), 'the proto ranks its candidates';

role B { token t:sym<b> { 'b' } }
my $gb = G but B;
ok $gb.parse('abb'), 'a mixin adding a candidate sees it';
nok G.parse('abb'), 'the base grammar does not, after the mixin registered it';
ok G.parse('aab'), 'and still ranks its own candidates';

role C { token t:sym<c> { 'c' } }
my $gc = G but C;
nok $gb.parse('abc'), 'the first mixin does not see a later sibling\'s candidate';
ok $gc.parse('abc'), 'the later sibling does';
