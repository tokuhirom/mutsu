use Test;

# An enum key read as a bare word in a body that runs many times: the value is
# remembered at the word and read by the compiled bodies.

plan 40;

enum E <aa bb cc>;
my enum F (ee => 'x', ff => 'y');

class C {
    has $.v = 2;
    method key { bb }
    method str { ff }
    method qual { E::cc }
    method core { Less }
    method is-cc { $!v == cc }
    method pick($n) { $n %% 2 ?? aa !! cc }
}

my $o = C.new;
sub all-same(&f, $want) { my $bad = 0; for ^300 { $bad++ unless f() === $want }; $bad }
is all-same({ $o.key }, bb), 0, 'a method that answers a key';
is all-same({ $o.str }, ff), 0, 'a key with a string value';
is $o.str.value, 'y', 'with its value';
is all-same({ $o.qual }, cc), 0, 'a qualified key';
is all-same({ $o.core }, Less), 0, 'a core key';
is all-same({ $o.is-cc }, True), 0, 'a key compared with an attribute';
is (^300).map({ $o.pick($_).Int }).sum, 300, 'a key in a branch';
is $o.key.^name, 'E', 'the key has its enum type';

{
    my sub count($n) { my $c = 0; my $i = 0; while $i < $n { $c++ if bb; $i++ }; $c }
    is count(500), 500, 'a key in a while loop';
    my sub zero($n) { my $c = 0; my $i = 0; while $i < $n { $c++ if aa; $i++ }; $c }
    is zero(500), 0, 'a key whose value is false';
    my sub less($n) { my $c = 0; my $i = 0; while $i < $n { $c++ if ($i cmp 100) == Less; $i++ }; $c }
    is less(300), 100, 'a cmp result compared with a key';
}

# The same spelling in several scopes.
{
    my enum G <xx yy>;
    sub outer-yy { yy }
    sub inner { my enum H (yy => 42); outer-yy().Int ~ yy.Int ~ ' ' }
    is inner() x 3, '142 142 142 ', 'an inner enum with a key of the same name';
}
{
    sub call-it(&f) { my enum K (bb => 77); bb.Int + f() }
    my $s = 0;
    $s += call-it({ bb.Int }) for ^200;
    is $s, 200 * 78, 'a block called where another enum has the key';
}
{
    my @r;
    for ^4 -> $i { my enum L (zz => 5); my &b = { zz.Int + $i }; @r.push(b()) }
    is @r.join(' '), '5 6 7 8', 'a block made in a loop';
}
{
    my $bb = 'scalar';
    is all-same({ bb }, bb), 0, 'a scalar of the same name is another symbol';
    is $bb, 'scalar', 'and keeps its value';
}
{
    my $s = 0;
    $s += (1, 2, 3).map({ $_ + cc }).sum for ^50;
    is $s, 600, 'a key in a map block';
    is (0, 1, 2, 1).grep({ $_ == bb }).elems, 2, 'a key in a grep block';
}

# A role mixed into a key.
{
    my role R { method hi { 'hi' } }
    enum M <mm nn>;
    class D { method m { mm } }
    my $d = D.new;
    $d.m for ^300;
    mm does R;
    is $d.m.hi, 'hi', 'a key a role was mixed into after many reads';
    is $d.m.Int, 0, 'with its value';
    is ((nn but R).hi, nn ~~ R), ('hi', False), 'but leaves the key itself alone';
}

# Enum declared later in the run.
{
    my $n = 0;
    for ^20 {
        $n += $o.key.Int;
        EVAL 'my enum Late <l1 l2>; l2.Int' if $_ == 10;
    }
    is $n, 20, 'an enum declared by EVAL in between';
}
{
    my @p = (^4).map({ start { my $s = 0; $s += $o.key.Int for ^300; $s } });
    is (await @p).sum, 1200, 'read by several threads';
}
{
    my sub f(E $x) { $x.Int }
    my $s = 0;
    $s += f(cc) for ^200;
    is $s, 400, 'a key passed to a typed parameter';
    my sub g(E $x = bb) { $x.Int }
    $s = 0;
    $s += g() for ^200;
    is $s, 200, 'a key as a default';
}

# The three-way comparisons, in a sub that runs often enough to be compiled.
{
    my sub three($a, $b) { ($a cmp $b) ~ ' ' ~ ($a <=> $b) }
    my sub strings($a, $b) { ($a cmp $b) ~ ' ' ~ ($a leg $b) }
    my sub warm(&f, *@args) { f(|@args) for ^300; f(|@args) }
    is warm(&three, 1, 2), 'Less Less', 'two Ints';
    is warm(&three, 2, 1.5e0), 'More More', 'an Int and a Num';
    is warm(&three, 2**60, 2e0**60), 'Same Same', 'a large Int and a Num';
    is warm(&three, 1/2, 0.5), 'Same Same', 'two Rats';
    is warm(&three, -Inf, 3), 'Less Less', 'an infinity';
    is warm(&strings, 'a', 'b'), 'Less Less', 'two strings';
    is warm(&strings, 10, 9), 'More Less', 'numbers under leg';
    is three(Less, More), 'Less Less', 'two keys';
}
{
    my sub is-same(E $a, E $b) { $a == $b }
    is-same(aa, bb) for ^300;
    my multi sub infix:<==>(E $a, E $b) { 'mine' }
    my sub own(E $a, E $b) { $a == $b }
    my $r;
    $r = own(aa, aa) for ^300;
    is $r, 'mine', 'an operator that takes the keys';
}

# The same comparisons outside any compiled body.
{
    is-deeply (Less == Less, Less == More, Less == -1, 1 == More), (True, False, True, True),
        'keys and Ints under ==';
    is-deeply (aa != aa, bb != cc, bb == True), (False, True, True), 'and under !=';
    is-deeply (bb == 1e0, cc == 2.0), (True, True), 'a key and another number';
    is-deeply ((aa|bb) == bb).so, True, 'a junction of keys';
    my multi sub infix:<==>(E $a, E $b) { 'mine' }
    is (bb == bb), 'mine', 'an operator of the scope that takes the keys';
    is-deeply (Less == Less), True, 'which does not take others';
}
