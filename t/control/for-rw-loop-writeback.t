use Test;

plan 4;

my @regex = <ab cd>;
for @regex <-> $w { $w.subst-mutate(/a/, 'X') }
is @regex.join(' '), 'Xb cd', 'regex subst-mutate writes through an rw loop parameter';

my @literal = <ab cd>;
for @literal <-> $w { $w.subst-mutate('a', 'X') }
is @literal.join(' '), 'Xb cd', 'literal subst-mutate writes through an rw loop parameter';

my @repeated = <ab cd>;
for @repeated <-> $w {
    $w.subst-mutate('a', 'X');
    $w.subst-mutate('b', 'Y');
}
is @repeated.join(' '), 'XY cd', 'the loop parameter remains aliased after a replacement';

my $s = 'ab';
$s.subst-mutate('a', 'X');
is $s, 'Xb', 'ordinary named receivers still receive the replacement';
