use Test;
use nqp;

# A `:=` declaration in the body of an `nqp::while`, which is no block: each
# turn binds the name anew, whatever the turn before bound it to.
plan 16;

class P { has $.v is rw }

sub alias($n) {
    my int $i = 0;
    my $x = 0;
    nqp::while($i < $n, nqp::stmts(($i = $i + 1), (my $c := $x), ($c = $c + $i)));
    $x
}
is alias(5), 15, 'an alias of one variable stores into it each turn';

sub swapped($n) {
    my int $i = 0;
    my $a = 1;
    my $b = 10;
    my @seen;
    nqp::while($i < $n, nqp::stmts(
        ($i = $i + 1),
        (my $c := $a),
        ($c = $c + 1),
        (my $d := $b),
        ($d = $d + $c),
        @seen.push("$c $d")));
    "$a $b @seen[]"
}
is swapped(3), '4 19 2 12 3 15 4 19', 'two aliases';

sub elements(@a) {
    my int $i = 0;
    nqp::while($i < @a.elems, nqp::stmts((my $c := @a[$i]), ($c = $c * 2), ($i = $i + 1)));
    @a
}
is-deeply elements([1, 2, 3]), [2, 4, 6], 'elements one after the other';

sub objects(@a) {
    my int $i = 0;
    my @got;
    nqp::while($i < @a.elems, nqp::stmts((my $c := @a[$i].v), @got.push($c), ($i = $i + 1)));
    @got
}
is-deeply objects([P.new(:v(1)), P.new(:v('x'))]), [1, 'x'], 'results of a call';

sub value($i) { "v$i" }
sub values-of($n) {
    my int $i = 0;
    my @got;
    my $died = 0;
    nqp::while($i < $n, nqp::stmts(
        ($i = $i + 1),
        (my $c := value($i)),
        @got.push($c),
        (try { $c = 1; CATCH { default { $died++ } } })));
    "@got[] $died"
}
is values-of(3), 'v1 v2 v3 3', 'a value stays read-only each turn';

sub plain($i) { "v$i" }
sub ints($n) {
    my int $i = 0;
    my $sum = 0;
    nqp::while($i < $n, nqp::stmts(($i = $i + 1), (my $c := plain($i).chars), ($sum = $sum + $c)));
    $sum
}
is ints(12), 27, 'integers';

sub lists($n) {
    my int $i = 0;
    my @got;
    nqp::while($i < $n, nqp::stmts(($i = $i + 1), (my $c := [$i, $i]), @got.push($c.elems + $c[0])));
    @got
}
is-deeply lists(3), [3, 4, 5], 'arrays';

sub mixed-kinds(@a, $x is copy) {
    my int $i = 0;
    my @got;
    nqp::while($i < @a.elems, nqp::stmts(
        nqp::if($i %% 2, (my $c := $x), nqp::null),
        nqp::if($i %% 2, ($c = $c + 1), nqp::null),
        (my $d := @a[$i]),
        @got.push($d),
        ($i = $i + 1)));
    "$x @got[]"
}
is mixed-kinds([1, 'a', 3], 5), '7 1 a 3', 'a variable in some turns only';

sub kept($n) {
    my int $i = 0;
    my @got;
    nqp::while($i < $n, nqp::stmts(($i = $i + 1), (my $c := value($i)), @got.push({ $c })));
    @got.map({ $_() }).join(' ')
}
like kept(3), /^ v\d ' ' v\d ' ' v3 $/, 'a closure over it';

sub param($p, $n) {
    my int $i = 0;
    my @got;
    nqp::while($i < $n, nqp::stmts(($i = $i + 1), (my $c := $p), @got.push($c)));
    @got
}
is-deeply param('q', 2), ['q', 'q'], 'a read-only parameter';
sub param-store($p, $n) {
    my int $i = 0;
    my $died = 0;
    nqp::while($i < $n, nqp::stmts(($i = $i + 1), (my $c := $p), (try { $c = 1; CATCH { default { $died++ } } })));
    $died
}
is param-store('q', 2), 2, 'whose alias refuses a store each turn';

sub changing($n) {
    my int $i = 0;
    my $x = 'a';
    my $y;
    nqp::while($i < $n, nqp::stmts(($i = $i + 1), (my $c := $x), ($y = $c), ($x = $x ~ $i)));
    "$x $y"
}
is changing(3), 'a123 a12', 'a source that changes after the bind';

sub typed($n) {
    my int $i = 0;
    my Int $x = 1;
    my $died = 0;
    nqp::while($i < $n, nqp::stmts(($i = $i + 1), (my $c := $x), (try { $c = 'no'; CATCH { default { $died++ } } })));
    "$x $died"
}
is typed(3), '1 3', 'a typed source';

sub nested($n) {
    my int $i = 0;
    my $x = 0;
    nqp::while($i < $n, nqp::stmts(
        ($i = $i + 1),
        (my int $j = 0),
        nqp::while($j < 2, nqp::stmts(($j = $j + 1), (my $c := $x), ($c = $c + 1)))));
    $x
}
is nested(3), 6, 'nested loops';

sub block($n) {
    my $i = 0;
    my $x = 0;
    while $i < $n { $i++; my $c := $x; $c = $c + $i }
    $x
}
is block(4), 10, 'a plain `while`';
sub rebound($n) {
    my int $i = 0;
    my $x = 0;
    my $y = 100;
    nqp::while($i < $n, nqp::stmts(($i = $i + 1), (my $c := $x), ($c := $y), ($c = $c + 1)));
    "$x $y"
}
is rebound(3), '0 103', 'a name bound again in the turn';
