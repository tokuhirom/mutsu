use Test;

plan 14;

# An `is raw` or sigilless parameter takes the container of the variable the
# caller passes. A `$z` that a routine further up has bound with `:=` is another
# variable, and that it is read-only says nothing about this one (#25382).
# The symbolic lookup below keeps every variable reachable by name.
sub unused { CALLER::MY::('\z') }

my $z = 1;
sub raw($x is raw) { $x++ }
sub raw-slurpy($x is raw, *%o where { True }) { $x++ }
sub raw-default($x is raw, :&k = { 1 }, *@r) { $x++ }
sub term(\x) { x++ }
sub term-slurpy(\x, *%o where { True }) { x++ }

sub pass-raw { raw($z); $z }
sub pass-raw-slurpy { raw-slurpy($z); $z }
sub pass-raw-default { raw-default($z); $z }
sub pass-term { term($z); $z }
sub pass-term-slurpy { term-slurpy($z); $z }

for &pass-raw, &pass-raw-slurpy, &pass-raw-default, &pass-term, &pass-term-slurpy -> &f {
    sub bound($p) { my $z := $p; f() ~ $z }
    $z = 1;
    is bound(9), '29', &f.name;
}

# What is read-only stays so.
sub parameter($p) { raw-slurpy($p) }
sub parameter-term($p) { term-slurpy($p) }
sub bound($p) { my $z := $p; raw-slurpy($z) }
sub bound-term($p) { my $z := $p; term-slurpy($z) }
sub captured($p) { my &c = { raw-slurpy($p) }; c() }
sub captured-term($p) { my &c = { term-slurpy($p) }; c() }
sub captured-bound($p) { my $z := $p; my &c = { raw-slurpy($z) }; c() }
sub captured-bound-term($p) { my $z := $p; my &c = { term-slurpy($z) }; c() }

for &parameter, &parameter-term, &bound, &bound-term, &captured, &captured-term,
        &captured-bound, &captured-bound-term -> &f {
    dies-ok { my $v = 1; f($v) }, &f.name ~ ' refuses the write';
}

{
    my $v = 1;
    sub writable($p is rw) { my $z := $p; raw-slurpy($z) }
    writable($v);
    is $v, 2, 'a variable bound to a writable parameter is written';
}
