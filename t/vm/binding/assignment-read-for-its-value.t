use Test;
use nqp;

# An assignment used as a condition or as an operand of an arithmetic or a
# comparison operator: `while ($i = $i + 1) < $n`. Its variable must hold the
# value for every reader, and an assignment used as a container still is one.

plan 36;

sub count($n) { my $i = 0; my $s = 0; while ($i = $i + 1) < $n { $s += $i }; "$i $s" }
is (^4).map({ count(2000) }).unique.join('|'), '2000 1999000', 'an assignment in a condition';
sub native(int $n) { my int $i = 0; my int $s = 0; while ($i = $i + 1) < $n { $s = $s + $i }; "$i $s" }
is (^4).map({ native(2000) }).unique.join('|'), '2000 1999000', 'the same with native ints';
sub update($n) { my $i = 0; my $s = 0; while ($i += 2) < $n { $s++ }; "$i $s" }
is (^4).map({ update(2000) }).unique.join('|'), '2000 999', 'an update';
sub drain(@a) { my $x; my @g; while $x = @a.shift { @g.push($x) }; "@g[] {$x.raku}" }
is drain([3, 2, 1, 0, 5]), '3 2 1 0', 'a condition that is an assignment';
sub until-form { my $i = 5; my $n = 0; until ($i = $i - 1) == 0 { $n++ }; "$i $n" }
is until-form(), '0 4', 'until';
sub cstyle { my $i; my $s = ''; loop ($i = 0; ($i = $i + 1) < 4; ) { $s ~= $i }; "$i $s" }
is cstyle(), '4 123', 'the condition of a loop statement';
sub modifier { my $i = 0; my $s = 0; $s += $i while ($i = $i + 1) < 5; "$i $s" }
is modifier(), '5 10', 'a statement modifier';

# Everyone sees the variable.
{ my $x = 1; my $r = ($x = 5) + $x; is "$r $x", '10 5', 'the right operand sees it' }
{ my $x = 1; my $r = $x + ($x = 5); is $x, 5, 'as a right operand' }
{ my $x; my $r = ($x = 3) + ($x = 4); is $x, 4, 'both operands' }
{ my $x; is (($x = 2) + 1 + 1), 4, 'a chain'; is $x, 2, 'and its variable' }
{ my $x = 0; my &c = { $x }; if ($x = 7) { is c(), 7, 'a closure sees it' } }
{ my $x = 0; my &c = { $x++ }; my $n = 0; while ($x = $x + 1) < 10 { c(); $n++ }; is "$x $n", '11 5', 'a closure writes it' }
{ my $x = 0; if ($x = 7) > 3 { is EVAL('$x'), 7, 'EVAL sees it' } }
{ our $v = 0; if ($v = 9) > 3 { is $OUR::v, 9, 'an our variable' } }
{ my $*d = 0; sub rd { $*d }; if ($*d = 4) > 3 { is rd(), 4, 'a dynamic variable' } }
{ my $x; if ($x = 0) { flunk 'false' } else { is $x, 0, 'a false condition' } }
{ my $x; if ($x = 0) { flunk 'false' } else { is $_, Any, 'the topic is left' given Any } }
{ my $x; unless ($x = 0) { is $x, 0, 'unless' } }
{ my Int $x; dies-ok { if ($x = 'a') > 1 { } }, 'the type is checked' }
{ my $x is default(8); if ($x = Nil) == 8 { pass 'the default is read' } else { flunk 'the default is read' } }
{ class C { has $.a is rw = 0; method m { my $n = 0; while ($!a = $!a + 1) < 5 { $n++ }; $n } }; my $o = C.new; is $o.m ~ $o.a, '45', 'an attribute' }
{ my \t = my $ = 1; if (t = 5) > 2 { is t, 5, 'a sigilless variable' } }
{ my $p := Proxy.new(FETCH => { 6 }, STORE => -> $, $v { }); if ($p = 1) == 6 { pass 'a Proxy is read' } else { flunk 'a Proxy is read' } }

# As a container.
{ my $x = 1; ($x = 5)++; is $x, 6, 'incremented' }
{ my $x = 1; ($x = 5) = 8; is $x, 8, 'assigned to' }
{ my $x = 1; ($x += 5) *= 2; is $x, 12, 'updated twice' }
{ my $x = 1; given ($x = 5) { $_++ }; is $x, 6, 'given' }
{ my $x = 1; $_++ for ($x = 5); is $x, 6, 'for' }
{ my $x = 1; sub inc($y is rw) { $y++ }; inc($x = 5); is $x, 6, 'an is rw parameter' }
{ my $x = 1; my $y := ($x = 5); $y++; is $x, 6, 'bound' }
{ my $x = 1; if ($x = 5) -> $y is rw { $y++ }; is $x, 6, 'a pointy if' }
{ my $x = 1; if ($x = 0) { } else { $x++ }; is $x, 1, 'an else branch' }

# The same with nqp ops.
sub nqp-count(int $n) {
    my int $i = 0;
    my int $s = 0;
    nqp::while(nqp::islt_i(($i = nqp::add_i($i, 1)), $n), ($s = nqp::add_i($s, $i)));
    "$i $s"
}
is (^4).map({ nqp-count(2000) }).unique.join('|'), '2000 1999000', 'an nqp loop';
sub nqp-find(\h, $n) {
    my int $j = -1;
    my int $e = h.elems;
    nqp::while(
      nqp::islt_i(($j = nqp::add_i($j, 1)), $e) && nqp::eqaddr(h.AT-POS($j) cmp $n, Order::Less),
      nqp::null);
    $j
}
is (^300).map({ nqp-find([1, 3, 5, 7], $_ % 9) }).unique.join(' '), '0 1 2 3 4', 'an nqp search';
