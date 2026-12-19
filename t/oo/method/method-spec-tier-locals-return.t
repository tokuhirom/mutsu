use Test;

# Compiled bodies of the specializing tier (ADR-22739) with `my` scalars and
# return specs. Each method is called past the settle point, then with
# something the compiled body may not take; the call must behave exactly as
# the method's frame does.

plan 12;

my constant N = 1500;

class Acc {
    has $.total = 0;
    method bump($a, $b) {
        my $x = $a * 2;
        my $y = $x + $b;
        my $z;
        $z = $y - $a;
        $!total = $z + $x + $y;
        self
    }
    method fresh($a) { my $u; $!total = $a; self }
}

my $acc = Acc.new;
$acc.bump($_, 1) for ^N;
my $i = N - 1;
is $acc.total, ($i + 1) + 2 * $i + (2 * $i + 1), '`my` scalars hold their values in a compiled body';
$acc.bump(1.5, 1);
is $acc.total, 9.5, 'an argument of another kind takes the frame';
$acc.bump($_, '3') for ^3;
is $acc.total, 16, 'a string argument coerced by the arithmetic';
$acc.fresh($_) for ^N;
is $acc.total, N - 1, 'an unassigned `my` does not disturb the body';

class Node { has $.r }
class Ret {
    has $.v = 0;
    method ok($a --> Ret:D) { $!v = $a; self }
    method nil($a --> Nil) { $!v = $a; 42 }
    method bad($a --> Node:D) { $!v = $a; Node }
    method int($a --> Int) { $!v = $a; $a }
}

my $r = Ret.new;
my $same = True;
for ^N { $same = False unless $r.ok($_) === $r }
ok $same, 'a checked return spec passes the receiver';
my $nils = 0;
for ^N { $nils++ if $r.nil($_) === Nil }
is $nils, N, '`--> Nil` returns Nil whatever the body ends with';
is $r.v, N - 1, 'and the body still stored';
for ^N { $r.ok($_) }
throws-like { $r.bad(5) }, X::TypeCheck::Return, 'a failing return check still dies';
is $r.v, 5, 'after the body ran on its frame';
my $sum = 0;
$sum += $r.int($_) for ^N;
is $sum, [+](^N), '`--> Int` results of a remembered kind';
throws-like { $r.int('s') }, X::TypeCheck::Return, 'a result of another kind is checked again';
is $r.v, 's', 'the refused call ran its body on the frame';
