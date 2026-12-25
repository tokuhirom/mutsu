use Test;

# `/^ <rule> $/` filed the rule's own captures in the outer Match as well
# (RakuLaws, S05-capture). It also kept only the first way the rule matched.

plan 14;

my regex word { \w+ }
my regex pair { (<word>) '-' $<right>=<word> }

ok 'ab-cd' ~~ /^ <pair> $/, 'the pair matches';
is $/.keys.join(' '), 'pair', 'the outer Match has the pair only';
is $/.list.elems, 0, 'and no positional capture';
is $<pair><right>, 'cd', 'the captures are in the pair';
is $<pair>[0], 'ab', 'also the positional one';

ok 'ab-cd' ~~ /^ <p=pair> $/, 'under an alias';
is $<p><right>, 'cd', 'the alias has the captures';
is $/.keys.sort.join(' '), 'p pair', 'and the outer Match both names';

ok 'ab-cd' ~~ /^ <&pair> $/, 'a call that does not capture';
is $/.keys.elems, 0, 'leaves nothing in the outer Match';

my regex nested { a <nested>? b }
my $m = ('aaabbb' ~~ /^ <nested> $/)<nested>;
is $m<nested><nested>, 'ab', 'each level of a recursive rule is in the one above';

my regex either { a || ab }
ok 'ab' ~~ /^ <either> $/, 'the match backtracks into the rule';

my $a = 1;
my regex rebound { :let $a = 5; (\d) }
ok '5' ~~ /^ <rebound> $/, 'a rule with :let';
is $/.list.elems, 0, 'keeps its captures to itself too';
