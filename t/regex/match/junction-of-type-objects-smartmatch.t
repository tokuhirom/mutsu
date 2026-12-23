use Test;

plan 24;

# Type tests that thread over a junction on either side, asked repeatedly:
# the first and the remembered answers agree.
sub twice(&check) { (check() xx 3).unique.join('|') }

my @n = 0.1e0, 2;
my @mixed = 1, 'a';
my @none;

is twice({ @n.all ~~ Numeric:D }), 'True', 'all of them';
is twice({ @mixed.all ~~ Numeric:D }), 'False', 'not all of them';
is twice({ @mixed.any ~~ Numeric:D }), 'True', 'any of them';
is twice({ @n.any ~~ Complex:D }), 'False', 'not any of them';
is twice({ @mixed.one ~~ Str }), 'True', 'one of them';
is twice({ @n.one ~~ Numeric }), 'False', 'more than one of them';
is twice({ @n.none ~~ Str }), 'True', 'none of them';
is twice({ @none.all ~~ Int }) ~ twice({ @none.any ~~ Int }), 'TrueFalse', 'an empty junction';
is twice({ @mixed.all !~~ Numeric:D }), 'True', 'negated';
is twice({ any(all(1, 2), 'a') ~~ Int }), 'True', 'a nested junction';
is twice({ any(1, 2) ~~ Junction }), 'True', 'a junction is a Junction';
is twice({ any(1, 2) ~~ Mu }), 'True', 'and a Mu';
ok (any(1, 2) ~~ Int) === True, 'the answer is a Bool';

is twice({ @n ~~ (Array:D | List:D | Seq:D) }), 'True', 'any of three types';
is twice({ 5 ~~ (Array:D | List:D | Seq:D) }), 'False', 'none of three types';
is twice({ @n ~~ (Array:D & Positional & Iterable) }), 'True', 'all of three types';
is twice({ @n ~~ (Array:D & Associative & Iterable) }), 'False', 'not all of three types';
is twice({ 5 !~~ (Str | Num | Rat) }), 'True', 'negated';
is twice({ any(1, 'a') ~~ (Rat | Num | Str) }), 'True', 'junctions on both sides';

my @asked;
class Asks { method ACCEPTS($x) { @asked.push('Asks'); $x eq 'yes' } }
class Never { method ACCEPTS($x) { @asked.push('Never'); False } }
ok 'yes' ~~ (Never | Asks | Never), 'an ACCEPTS of its own';
is @asked.join(' '), 'Never Asks', 'asked in order, up to the first that holds';
@asked = ();
nok any('no', 'nope') ~~ Asks, 'and for each eigenstate';

subset Small of Int where * < 10;
is (for 5, 50, 5 { $_ ~~ (Str | Num | Small) }).join('|'), 'True|False|True', 'a subset reads the value';

{
    my sub infix:<|>(*@types) { Int }
    nok 'a' ~~ (Str | Num | Rat), 'an operator of the program joins the types';
}
