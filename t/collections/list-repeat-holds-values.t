use v6;
use Test;

# `LHS xx N` holds the values that LHS gives, without the container it reads
# them from. An endless `LHS xx *` hands out LHS itself, read when it is pulled.

plan 26;

my $l = (1, 2);
is-deeply ($l xx 2).raku, '((1, 2), (1, 2)).Seq', 'a list in a scalar';
is-deeply ($l xx 1).raku, '((1, 2),).Seq', 'once';
is-deeply ($l xx 2e0).raku, '((1, 2), (1, 2)).Seq', 'with a Num count';
is-deeply ($l xx True).raku, '((1, 2),).Seq', 'with a Bool count';
is-deeply ([1, 2].item xx 2).raku, '([1, 2], [1, 2]).Seq', 'an itemized array';
is-deeply (${ a => 1 } xx 2).raku, '({:a(1)}, {:a(1)}).Seq', 'an itemized hash';
is ($l xx 2)[0].VAR.^name, 'List', 'an element has no container';

sub param($a) { ($a xx 2).raku }
is-deeply param((1, 2)), '((1, 2), (1, 2)).Seq', 'a parameter';
my @a = (1, 2), 3;
is-deeply (@a[0] xx 2).raku, '((1, 2), (1, 2)).Seq', 'an array element';
class A { has $.x; method own { ($!x xx 2).raku } }
is-deeply A.new(x => (1, 2)).own, '((1, 2), (1, 2)).Seq', 'an attribute';
sub scalar { my $z = (1, 2); $z }
is-deeply (scalar() xx 2).raku, '((1, 2), (1, 2)).Seq', 'the value of a call';
is-deeply (scalar() xx 2e0).raku, '((1, 2), (1, 2)).Seq', '... with a Num count';
my $n = 40;
is-deeply (scalar() xx $n)[39].raku, '(1, 2)', '... with a count in a variable';
is-deeply (($l, 3) xx 2).raku, '(($(1, 2), 3), ($(1, 2), 3)).Seq', 'an item within a list stays one';
is-deeply &infix:<xx>($l, 2).raku, '($(1, 2), $(1, 2)).Seq', 'the routine keeps the container';

is-deeply (2 Rxx $l).raku, '((1, 2), (1, 2)).Seq', 'the reversed operator';
is-deeply (2 Rxx |(1, 2)).raku, '(1, 2, 1, 2).Seq', '... with a slip';

my $array = [1, 2];
($array xx 2)[0].push(3);
is-deeply $array, [1, 2, 3], 'the value is the same array';

my $code = -> { 3 };
is ($code xx 2)[0].^name, 'Block', 'code in a variable is a value';
is ($code xx $n).elems, 40, '... as often as asked';
is ($code xx $n)[39].(), 3, '... that can be called';

is-deeply ($l xx *).head(2).raku, '($(1, 2), $(1, 2)).Seq', 'an endless repetition keeps the container';
my $x = 5;
my $endless = $x xx *;
my $sum = $x + 1 xx *;
$x = 8;
is $endless.head(2), (8, 8), 'and reads the variable when it is pulled';
is $sum.head, 9, 'also within an expression';
is (1, 2).map({ ($_ xx *).head(2).sum }), (2, 4), 'the topic is the one of the block around it';
is (1, 2).map({ ($^v xx *).head(2).sum }), (2, 4), 'a placeholder belongs to the block around it';
