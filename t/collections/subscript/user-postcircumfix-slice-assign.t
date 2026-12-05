use Test;

# A slice assignment through a user `postcircumfix:<[ ]>` candidate that
# delegates to the CORE routine (Array::Rounded's idiom) stores each value
# in the element its index addresses (#20310).

plan 5;

my class R is Array {}
my constant &old = &postcircumfix:<[ ]>;
proto sub postcircumfix:<[ ]>($, |) {*}
multi sub postcircumfix:<[ ]>(R:D \SELF, Any:D \index) is raw { old SELF, index.round }
multi sub postcircumfix:<[ ]>(R:D \SELF, Any:D \index, |c) is raw { old SELF, index.round, |c }
multi sub postcircumfix:<[ ]>(R:D \SELF, List:D \index) is raw { old SELF, index.map(*.round) }
multi sub postcircumfix:<[ ]>(R:D \SELF, List:D \index, |c) is raw { old SELF, index.map(*.round), |c }

my @a is R = <a b c d e>;
@a[0.4, 1.4] = <S Z>;
is-deeply @a.List, <S Z c d e>, 'a slice through the candidate stores each value';
is-deeply @a[0.4, 1.4], <S Z>, 'and reads back through it';
@a[2.6] = 'Q';
is @a[3], 'Q', 'a single index still rounds';

my @b = <a b c>;
old(@b, (0, 1), <X Y>);
is-deeply @b, [<X Y c>], 'the CORE assignment form takes a slice';
my %h;
postcircumfix:<{ }>(%h, <a b>, (1, 2));
is-deeply %h, {a => 1, b => 2}, 'and a key slice';
