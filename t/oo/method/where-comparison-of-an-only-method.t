use Test;

# An only method whose `where` clause is one comparison with an Int replays a
# planned call under that comparison: warm each call site, then hand it a value
# the clause refuses.

class C {
    has $.seen is rw = 0;
    method star($x where * > 0) { $x + 1 }
    method flipped($x where 10 >= *) { $x + 1 }
    method topic($x where { $_ > 0 }) { $x + 1 }
    method named-block($x where { $x > 0 }) { $x + 1 }
    method bare(Int $x where $x > 0) { $x + 1 }
    method two($a where * > 0, $b where * < 5) { $a * 10 + $b }
    method count($x where { $!seen++; $_ > 0 }) { $x }
    method opt($x where { $_ > 0 } = 4) { $x }
    method ne($x where * != 3) { $x }
    method other($x where { $_.chars > 2 }) { $x }
    method !priv($x where * > 0) { $x + 1 }
    method priv($x) { self!priv($x) }
    method call-star($x) { self.star($x) }
}
class D is C { method star($x where * > 100) { callsame() + 1 } }

my $c = C.new;
sub warm($name, $good, $bad, $want) {
    my $sum = 0;
    for ^400 { $sum += $c."$name"($good) }
    is $sum, 400 * $want, "$name accepts";
    dies-ok { $c."$name"($bad) }, "$name refuses";
    is $c."$name"($good), $want, "$name accepts afterwards";
}
warm 'star', 3, 0, 4;
warm 'flipped', 10, 11, 11;
warm 'topic', 3, -1, 4;
warm 'named-block', 3, 0, 4;
warm 'bare', 3, 0, 4;
warm 'ne', 4, 3, 4;
warm 'priv', 3, 0, 4;
warm 'call-star', 3, 0, 4;

# One call site, values on both sides of the clause.
my @got;
for ^600 -> $i {
    my $v = $i %% 7 ?? -$i !! $i;
    @got.push: (try $c.star($v)) // 'refused';
}
is @got.grep('refused').elems, 86, 'a site sees every refusal';
is @got[599], 600, '... and every answer';

my @types;
for ^400 { @types.push: $c.star($_ %% 2 ?? 2 !! 2.5) }
is @types.sum, 200 * 3 + 200 * 3.5, 'a Rat goes the general way';

is ([+] (^300).map: { $c.two(2, 3) }), 300 * 23, 'two clauses';
dies-ok { $c.two(2, 5) }, 'the second refuses';
dies-ok { $c.two(0, 3) }, 'the first refuses';

$c.count(1) for ^300;
is $c.seen, 300, 'a clause with an effect runs once a call';

is ([+] (^300).map: { $c.opt }), 1200, 'an omitted parameter';
is ([+] (^300).map: { $c.opt(2) }), 600, '... and a given one';
dies-ok { $c.opt(0) }, '... which is checked';

is ([~] (^300).map: { $c.other('abc') }).chars, 900, 'a clause that calls a method';
dies-ok { $c.other('ab') }, '... refuses';

my $d = D.new;
is ([+] (^300).map: { $d.star(101) }), 300 * 103, 'the overriding clause, then callsame';
dies-ok { $d.star(3) }, "the subclass's clause refuses what the parent takes";

my $msg = '';
{ $c.star(0); CATCH { default { $msg = .message } } }
like $msg, /'Constraint type check failed'/, 'the error is the binding error';

{
    my $v = 3;
    my $n = 0;
    for ^300 { $n += $c.star($v) }
    is $n, 1200, 'the argument is a variable';
    $v = 0;
    dies-ok { $c.star($v) }, '... whose new value is asked';
}

done-testing;
