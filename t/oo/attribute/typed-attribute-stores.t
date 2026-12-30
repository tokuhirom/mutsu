# Stores into scalar attributes with a declared type other than Int, Str, Num
# and Bool, repeated until the method runs compiled (#23199).

use Test;

plan 37;

my constant N = 400;

class P { has $.v = 1 }
class Q is P { }
role Ro { }
class PR does Ro { }
enum Co <red green>;
subset Even of Int where * %% 2;
class A::B { }

class S {
    has UInt $.u;
    has Numeric $.n;
    has Real $.r;
    has Cool $.c;
    has Rat $.rat;
    has P $.p;
    has Ro $.ro;
    has Co $.co;
    has Even $.even;
    has Int:D $.d = 1;
    has P:D $.pd = P.new;
    has A::B $.ab;
    has uint8 $.byte;
    has Any $.any;
    has Mu $.mu;
    has $.calls = 0;

    method tick()     { $!calls++; self }
    method set-u($v) { $!u = $v; self }
    method set-n($v) { $!n = $v; self }
    method set-r($v) { $!r = $v; self }
    method set-c($v) { $!c = $v; self }
    method set-rat($v) { $!rat = $v; self }
    method set-p($v) { $!p = $v; self }
    method set-ro($v) { $!ro = $v; self }
    method set-co($v) { $!co = $v; self }
    method set-even($v) { $!even = $v; self }
    method set-d($v) { $!d = $v; self }
    method set-pd($v) { $!pd = $v; self }
    method set-ab($v) { $!ab = $v; self }
    method set-byte($v) { $!byte = $v; self }
    method set-any($v) { $!any = $v; self }
    method both($x, $y)  { $!u = $x; $!n = $y; self }
    method after($v)     { self.tick; $!u = $v; self }
    method after-p($v)   { self.tick; $!p = $v; self }
    method value($v)     { ($!n = $v) }
    method get-u()    { $!u }
    method get-n()    { $!n }
    method get-p()    { $!p }
    method get-byte() { $!byte }
    method get-even() { $!even }
}

my $s = S.new;
for ^N {
    $s.set-u($_); $s.set-n($_ * 1e0); $s.set-r($_ / 2); $s.set-c("c$_"); $s.set-rat(1.5);
    $s.set-co(green); $s.set-even(2 * $_); $s.set-d($_); $s.set-any(red);
}
is $s.get-u, N - 1, 'UInt';
is-deeply $s.get-n, (N - 1) * 1e0, 'Numeric';
is $s.r, (N - 1) / 2, 'Real';
is $s.c, "c{N - 1}", 'Cool';
is $s.rat, 1.5, 'Rat';
is $s.co, green, 'an enum';
is $s.get-even, 2 * (N - 1), 'a subset';
is $s.d, N - 1, 'Int:D';
is $s.any, red, 'an enum value in Any';

my $p = P.new;
my $q = Q.new(:v(7));
my $pr = PR.new;
my $ab = A::B.new;
for ^N { $s.set-p($p); $s.set-p($q); $s.set-ro($pr); $s.set-pd($q); $s.set-ab($ab); }
ok $s.get-p === $q, 'a subclass object';
ok $s.ro === $pr, 'an object of a role';
ok $s.pd === $q, 'P:D';
ok $s.ab === $ab, 'a qualified class name';

$s.set-p(P) for ^N;
ok $s.get-p === P, 'the type object itself';
$s.set-p(Nil) for ^N;
ok $s.get-p === P, 'Nil resets to the type object';
$s.set-n(Nil) for ^N;
ok $s.get-n === Numeric, 'Nil resets a built-in type';

$s.set-byte(300) for ^N;
is $s.get-byte, 44, 'a sized native type wraps';

throws-like { $s.set-u(-1) },      X::TypeCheck::Assignment, 'UInt refuses a negative';
throws-like { $s.set-u("x") },     X::TypeCheck::Assignment, 'UInt refuses a Str';
is $s.get-u, N - 1, 'and the old value stays';
throws-like { $s.set-n("x") },     X::TypeCheck::Assignment, 'Numeric refuses a Str';
throws-like { $s.set-r(1i) },      X::TypeCheck::Assignment, 'Real refuses a Complex';
throws-like { $s.set-p($pr) },     X::TypeCheck::Assignment, 'a class refuses another';
throws-like { $s.set-co(1) },      X::TypeCheck::Assignment, 'an enum refuses an Int';
throws-like { $s.set-even(3) },    X::TypeCheck::Assignment, 'a subset refuses';
throws-like { $s.set-d(Int) },     X::TypeCheck::Assignment, 'Int:D refuses Int';
throws-like { $s.set-pd(P) },      X::TypeCheck::Assignment, 'P:D refuses P';

# Two stores in one method.
$s.both($_, $_ * 2) for ^N;
is ($s.get-u, $s.get-n).join(','), "{N - 1},{2 * (N - 1)}", 'two stores';
throws-like { $s.both(5, "x") }, X::TypeCheck::Assignment, 'the second one fails';
is $s.get-u, 5, 'and the first one is made';

# After another method call, whose effect may not be repeated.
{
    my $t = S.new;
    $t.after($_) for ^N;
    try $t.after(-1);
    is ($t.get-u, $t.calls).join(','), "{N - 1},{N + 1}", 'a store after a call';
    $t.after-p($q) for ^N;
    is ($t.get-p === $q, $t.calls).join(','), "True,{2 * N + 1}", 'an object after a call';
}

# Enum values written in the method.
{
    class E {
        has Co $.co;
        has $.free;
        method go()   { $!co = green; $!free = red; self }
        method flip() { $!co = $!co === red ?? green !! red; self }
        method name() { green ~ '' }
    }
    my $e = E.new;
    $e.go for ^N;
    is "$e.co()$e.free()", 'greenred', 'enum values from the method itself';
    $e.flip for ^(N + 1);
    is $e.co, red, 'and compared';
    my $names = '';
    $names = $e.name for ^N;
    is $names, 'green', 'and as text';
}

my $sum = 0;
$sum += $s.value($_) for ^N;
is $sum, (^N).sum, 'the value of the store';

# A class that comes into being later is known to the check.
{
    my $late = EVAL 'class Late is P { }; Late.new' if False;
    use MONKEY-SEE-NO-EVAL;
    $late = EVAL 'class Late is P { }; Late.new';
    $s.set-p($late) for ^N;
    ok $s.get-p === $late, 'a class declared later';
}
