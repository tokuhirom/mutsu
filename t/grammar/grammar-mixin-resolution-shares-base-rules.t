use Test;

plan 9;

# A mixin resolves each rule as its own scopes followed by the base grammar's
# rules (ADR-22723). The base part is shared between sibling mixins and must
# follow later changes to the base grammar. (`augment grammar` would be the
# natural way to add the later rule; it does not parse yet, #22737.)

role Base {
    proto token n {*}
    token n:sym<g> { 'g' }
    token TOP { <n>+ }
}
grammar G does Base { token extra { 'e' } }
role L1 does Base { token n:sym<a> { 'a' } }
role L2 does Base { token n:sym<b> { 'b' } }
role Over { token extra { 'E' } }

my $m1 = G but L1;
my $m2 = G but L2;

ok $m1.parse('gag'), 'a mixin sees the base variant and its own';
nok $m1.parse('gb'), 'but not a sibling\'s variant';
ok $m2.parse('gbg'), 'the sibling sees its own variant';
nok $m2.parse('ga'), 'and not the first mixin\'s';
ok G.parse('gg'), 'the base grammar sees only its own variants';

is ~$m1.parse('e', :rule<extra>), 'e', 'an inherited plain rule resolves through the base';
is ~(G but Over).parse('E', :rule<extra>), 'E', 'a mixin\'s own rule wins over the base';

G.^add_method('later', my token { 'z' });
is ~$m1.parse('z', :rule<later>), 'z', 'a rule added to the base later reaches an existing mixin';
is ~$m2.parse('z', :rule<later>), 'z', 'and its sibling';
