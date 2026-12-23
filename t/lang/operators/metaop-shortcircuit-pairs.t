use Test;

# `X` and `Z` over a short-circuiting operator make one result per pair, and
# thunk only a parenthesized literal list (#23352).

plan 27;

is-deeply ((1, 0) X|| (3, 4)), (1, 1, 3, 4).Seq, 'X||';
is-deeply ((1, 0) X&& (3, 4)), (3, 4, 0, 0).Seq, 'X&&';
is-deeply ((1, 0, 2) Xor (3, 4)), (1, 1, 3, 4, 2, 2).Seq, 'Xor';
is-deeply ((1, 0) Xand (3, 4)), (3, 4, 0, 0).Seq, 'Xand';
is-deeply ((1, Any) Xorelse (3, 4)), (1, 1, 3, 4).Seq, 'Xorelse';
is-deeply ((1, Any) X// (3, 4)), (1, 1, 3, 4).Seq, 'X//';
is-deeply ((Int, 1) Xandthen (3, 4)), (3, 4).Seq, 'Xandthen drops an undefined left element';
is-deeply ((Int, 1) Zandthen (3, 4)), (4,).Seq, 'Zandthen';
is-deeply ((1, 0) Z|| (3, 4)), (1, 4).Seq, 'Z|| makes a Seq';
is-deeply ((0, 1) X|| ()), ().Seq, 'an empty right operand';
is-deeply (() X|| (1, 2)), ().Seq, 'an empty left operand';
is-deeply ((1, 0) X|| (3, 4) X|| (5,)), (1, 1, 3, 4).Seq, 'a chain';
my @b = 3, 4;
is-deeply ((1, 0) X|| @b), (1, 1, 3, 4).Seq, 'an array on the right';
is-deeply ((1, 0) X|| 1..3), (1, 1, 1, 1, 2, 3).Seq, 'a range on the right';
is-deeply ((1, 0) X|| (3, |(4, 5))), (1, 1, 3, 4, 5).Seq, 'a slip in the list';
is-deeply ((1, 0) X|| (3 .. *)).head(3), (1, 1, 1).Seq, 'an endless right operand';

# How often the right operand runs.
my $i = 0;
my @z = (0, 0) X|| ($i++, $i++);
is-deeply (@z, $i), ([0, 1, 2, 3], 4), 'a parenthesized list runs per pair';
$i = 0;
@z = (1, 1) X|| ($i++, $i++);
is-deeply (@z, $i), ([1, 1, 1, 1], 0), '... only when it is needed';
$i = 0;
@z = (0, 0) X|| $i++, $i++;
is-deeply (@z, $i), ([0, 1, 0, 1], 2), 'a bare list runs once';
$i = 0;
@z = (1, 1) Z|| $i++, $i++;
is-deeply (@z, $i), ([1, 1], 2), '... even when it is not needed';
$i = 0;
@z = (1, 1) X// ($i++, $i++);
is-deeply (@z, $i), ([1, 1, 1, 1], 0), 'X// thunks';
$i = 0;
@z = (1, 1) X|| [$i++, $i++];
is-deeply (@z, $i), ([1, 1, 1, 1], 2), 'an array composer runs once';
$i = 0;
@z = (1, 0, 3) Z|| ($i++, $i++);
is-deeply (@z, $i), ([1, 0], 1), 'Z|| stops at the shorter list';

# The topic.
is-deeply ((1, 2) Xandthen ($_, 5)), (1, 5, 2, 5).Seq, 'Xandthen sets the topic';
is-deeply ((1, 2) Zandthen ($_, $_ + 5)), (1, 7).Seq, 'Zandthen sets the topic';
sub g($x) { $i++; $x }
$i = 0;
@z = (1, 2) Zandthen (g($_), g(4));
is-deeply (@z, $i), ([1, 4], 2), 'Zandthen runs one element per pair';
$i = 0;
@z = (1, 2) Xandthen g(9);
is-deeply (@z, $i), ([9, 9], 1), 'a call on the right runs once';
