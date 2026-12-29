# `try { return ... }` in compiled method bodies (ADR-22989): the `return`
# ends the method from inside the `try`. No `use Test`: it would keep some call
# forms out of the tier.

my $planned = 0;
sub is-eq($got, $want, $name) {
    $planned++;
    my $ok = $got.raku eq $want.raku;
    say ($ok ?? "ok" !! "not ok"), " $planned - $name";
    say "# got $got.raku(), expected $want.raku()" unless $ok;
}
sub warm(&f) { f() for ^400 }

class Callee {
    has $.calls is rw = 0;
    method ok($x) { $!calls++; $x * 2 }
    method dies($x) { $!calls++; die "mine $x" if $x > 2; $x }
    method fails($x) { $!calls++; fail "soft $x" if $x > 2; $x }
    method odd($x) { $!calls++; $x > 2 ?? "text" !! $x }
}

class C {
    has $.o = Callee.new;
    has $.seen is rw = 0;
    has @.l = 1, 2, 3;

    method plain($x) { try { return $!o.ok($x) }; "after" }
    method typed($x --> Numeric) { try { return $!o.ok($x) }; 0 }
    method dying($x) { try { return $!o.dies($x) }; $! ?? "caught $!.message()" !! "none" }
    method failing($x) { try { return $!o.fails($x) }; $! ?? "caught $!.message()" !! "none" }
    method wrong($x --> Int) { try { return $!o.odd($x) }; 0 }
    method some($x) { try { return $!o.ok($x) if $x > 1; $!seen = $x }; "seen $!seen" }
    method stored($x) { $!seen = $x; try { $!seen = $!seen + 1; return $!seen }; 0 }
    method two($x) { try { return $!o.dies($x) }; try { return $!o.ok($x) }; "end" }
    method nothing($x) { try { $!o.ok($x); return }; 1 }
    method list($x) { try { return ($x, $!o.ok($x)) }; 1 }
    method array() { try { return @!l }; 1 }
    method local($x) { my $v = $x; try { $v = $v + 1; return $v }; 0 }
}

my $c = C.new;
sub all-of($x) {
    $c.plain($x); $c.typed($x); $c.dying($x); $c.failing($x); $c.wrong($x); $c.some($x);
    $c.stored($x); $c.two($x); $c.nothing($x); $c.list($x); $c.array; $c.local($x)
}
warm { all-of(1); $c.some(2) };

is-eq $c.plain(4), 8, 'the value of a return inside a try';
is-eq $c.typed(4), 8, 'with a declared return type';
is-eq $c.typed(1.5), 3.0, 'and another kind of number';
is-eq $c.dying(1), 1, 'a callee that does not die';
is-eq $c.dying(5), "caught mine 5", 'one that dies goes on after the try';
is-eq $c.dying(1), 1, 'and the next call returns again';
is-eq $c.failing(5), "caught soft 5", 'a Failure thrown in the try';
is-eq $c.some(3), 6, 'a conditional return that returns';
is-eq $c.some(1), "seen 1", 'and one that does not';
is-eq $c.stored(5), 6, 'attribute stores before the return';
is-eq $c.seen, 6, 'are kept';
is-eq $c.two(5), 10, 'a second try after one that died';
is-eq $c.nothing(5), Nil, 'a return without a value';
is-eq $c.list(5), (5, 10), 'a list';
is-eq $c.array, [1, 2, 3], 'an array attribute';
is-eq $c.local(5), 6, 'a variable of the method';

my $r = try { $c.wrong(5) };
is-eq $!.^name, 'X::TypeCheck::Return', 'a value of the wrong type is an error of the method';
is-eq $c.wrong(1), 1, 'and one of the right type is returned';

my $calls = $c.o.calls;
$c.plain(4); $c.typed(4); $c.dying(5); $c.list(3);
is-eq $c.o.calls - $calls, 4, 'nothing in a try runs twice';

sub outer-error($x) { try { die "mine" }; $c.dying($x); $!.message }
is-eq outer-error(5), "mine", 'the caller\'s $! is its own';
is-eq outer-error(1), "mine", 'also after a return from the try';

my $caught = 0;
$caught++ if $c.dying(5).starts-with("caught") for ^200;
is-eq $caught, 200, 'every one of many errors is caught';

say "1..$planned";
