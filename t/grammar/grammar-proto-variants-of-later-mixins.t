use Test;

# The proto-variant index is extended, not rebuilt, when a new generation only
# adds token keys (#22676). Each mixin type below adds its own variants after
# earlier parses have used the index; every parse must see exactly the
# variants of its own type, in declaration order.

role Digits { token num:sym<d> { \d+ } }
role Words  { token num:sym<w> { 'one' | 'two' } }
role Both   { token num:sym<d> { \d+ }; token num:sym<w> { 'one' | 'two' } }

grammar Base {
    proto token num {*}
    token TOP { <num> }
}

my $d = Base but Digits;
ok $d.parse('42'), 'first mixin parses its variant';
nok $d.parse('one'), 'first mixin lacks the other variant';

my $w = Base but Words;
ok $w.parse('two'), 'second mixin added later parses its variant';
nok $w.parse('42'), 'second mixin does not see the first one\'s variant';
ok $d.parse('7'), 'first mixin still parses after the index grew';

my $b = Base but Both;
is $b.parse('one')<num>.Str, 'one', 'third mixin sees both of its variants (words)';
is $b.parse('12')<num>.Str, '12', 'third mixin sees both of its variants (digits)';

grammar Later is Base {
    token num:sym<x> { 'x' }
}
ok Later.parse('x'), 'a grammar declared after the mixins files its variant';
nok Base.parse('x'), 'the parent does not see the child\'s variant';

done-testing;
