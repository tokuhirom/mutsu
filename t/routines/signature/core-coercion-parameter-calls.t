use Test;

# A coercing parameter given a plain value of another core type converts it as
# it binds. Each call is repeated, so that the fast paths see it.

sub i(Int() $x)      { $x }
sub id(Int:D() $x)   { $x }
sub s(Str() $x)      { $x }
sub n(Num() $x)      { $x }
sub u(Numeric() $x)  { $x }
sub r(Real() $x)     { $x }
sub b(Bool() $x)     { $x }
class C {
    method i(Int() $x)  { $x }
    method s(Str() $x)  { $x }
    method n(Num() $x)  { $x }
    method b(Bool() $x) { $x }
    method two(Int() $x, Str() $y) { ($x, $y) }
}
my &bi = -> Int() $x { $x };
my &bs = -> Str() $x { $x };

my @cases =
    (&i,  "3", 3), (&i, "-7", -7), (&i, "007", 7), (&i, "+5", 5), (&i, "1_000", 1000),
    (&i,  " 8 ", 8), (&i, "3.7", 3), (&i, "0x1F", 31), (&i, "-0", 0),
    (&i,  "123456789012345678901", 123456789012345678901),
    (&i,  3.7, 3), (&i, -3.7, -3), (&i, 2.5e0, 2), (&i, -2.5e0, -2), (&i, 1e20, 100000000000000000000),
    (&i,  5, 5), (&id, "3", 3), (&id, 3.7, 3),
    (&s,  3, "3"), (&s, -4, "-4"), (&s, 10**30, "1000000000000000000000000000000"),
    (&s,  3.70, "3.7"), (&s, 1e0, "1"), (&s, -0e0, "-0"), (&s, NaN, "NaN"), (&s, "x", "x"),
    (&n,  3, 3e0), (&n, "3", 3e0), (&n, 0.5, 0.5e0), (&n, "1e3", 1000e0),
    (&u,  "3", 3), (&u, "3.5", 3.5), (&u, 2, 2), (&r, "3", 3), (&r, "2e0", 2e0),
    (&b,  0, False), (&b, 3, True), (&b, "", False), (&b, "0", True), (&b, 0e0, False),
    (&bi, "3", 3), (&bi, 3.7, 3), (&bi, 4, 4), (&bs, 3, "3"), (&bs, 0.5, "0.5");

for @cases -> ($f, $in, $want) {
    my @got = (^4).map: { $f($in) };
    is-deeply @got, [$want xx 4], "&{$f.name || 'block'}\({$in.raku})";
}

# Failures and the exceptions a value raises stay what they were.
for ^3 {
    ok i("abc") ~~ Failure, 'a string that is no number is a Failure';
    dies-ok { i(NaN).Str }, 'NaN is no Int';
    is-deeply i(True), True, 'a Bool is an Int already';
    is i(<42>).^name, 'IntStr', 'so is an allomorph';
}

# The argument of a method.
my $c = C.new;
is-deeply (^3).map({ $c.i("12") }).List, (12, 12, 12), 'method Int()';
is-deeply (^3).map({ $c.i(12.5) }).List, (12, 12, 12), 'method Int() given a Rat';
is-deeply (^3).map({ $c.s(12) }).List, ("12", "12", "12"), 'method Str()';
is-deeply (^3).map({ $c.n(12) }).List, (12e0, 12e0, 12e0), 'method Num()';
is-deeply (^3).map({ $c.b(12) }).List, (True, True, True), 'method Bool()';
is-deeply (^3).map({ $c.two("1", 2) }).List, ((1, "2") xx 3).List, 'two of them';
is-deeply ("1", 2, 3.5, "4").map({ $c.i($_) }).List, (1, 2, 3, 4), 'one site, several types';

# The caller's variable keeps its value.
{
    my $v = "12";
    my Str $t = "13";
    my @a = "14", 15;
    for ^3 {
        is-deeply (i($v), i($t), i(@a[0]), i(@a[1])), (12, 13, 14, 15), 'containers are read';
        is-deeply $c.i($v), 12, '... by a method';
        is-deeply bi($v), 12, '... by a block';
    }
    is-deeply ($v, $t, @a[0]), ("12", "13", "14"), 'and keep their values';
}

# Another parameter's failure reports the arguments.
sub two(Int() $a, Str() $b, Int $c) { ($a, $b, $c) }
for ^3 {
    is-deeply two("1", 2, 3), (1, "2", 3), 'converted beside a checked one';
    throws-like { two("1", 2, "x") }, X::TypeCheck::Binding::Parameter, 'the checked one fails';
}

# A default, a `where` and a body that writes to its own copy.
sub d(Int() $x = "7") { $x }
sub w(Int() $x where * > 2) { $x }
sub cp(Int() $x is copy) { $x += 1; $x }
for ^3 {
    is-deeply (d(), d("8")), (7, 8), 'a default is converted';
    is-deeply w("3"), 3, 'a where sees the converted value';
    dies-ok { w("1") }, '... and refuses it';
    is-deeply cp("3"), 4, 'is copy';
}

# A multi chosen by a coercing candidate.
multi m(Int() $x, 1) { "one $x.^name()" }
multi m(Int() $x, 2) { "two $x.^name()" }
is (^3).map({ m("5", 1) ~ m("5", 2) }).join(','), ('one Inttwo Int' xx 3).join(','), 'multi';

# An integer computation over the converted value.
sub sq(Int() $x) { $x * $x + 1 }
is-deeply ("3", 3, 3.5, "4", 5).map({ sq($_) }).List, (10, 10, 10, 17, 26), 'computes on the Int';
my $sum = 0;
$sum += sq("3") + sq($_) for ^200;
is $sum, 200 * 10 + (^200).map({ $_ * $_ + 1 }).sum, 'in a hot loop';

# A subset the program declares under the name of a core type.
{
    my subset Even of Int where * %% 2;
    sub e(Even() $x) { $x }
    is-deeply (^3).map({ e("4") }).List, (4, 4, 4), 'a subset target';
    dies-ok { e("3") }, '... checks the value';
}

done-testing;
