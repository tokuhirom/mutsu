use Test;

# ADR-19693 D4: a slot method frame (ADR-18393) reads and writes no name, so
# no by-name rw writeback is ever drained while it runs. A debug build asserts
# it. The one way such a frame reaches user code is an arithmetic op whose
# operand type has a user operator candidate; the candidate's own rw calls
# and caller writes must drain in its frame, not in the slot frame.

plan 6;

class V { has $.n }

sub bump($x is rw) { $x++ }

my $calls = 0;
multi infix:<+>(V $a, V $b) {
    my $sum = $a.n;
    bump($sum) for ^$b.n;
    $calls++;
    V.new(n => $sum)
}

class Acc {
    method add($a, $b) { $a + $b }
}

my $acc = Acc.new;
my $r;
$r = $acc.add(V.new(n => 2), V.new(n => 3)) for ^20;
is $r.n, 5, 'a user operator called from a slot method steps its own rw local';
is $calls, 20, 'and writes the outer variable it closes over on every call';

my $total = 0;
for ^10 {
    $total += $acc.add($_, 1);
}
is $total, 55, 'the same method on Ints, after the user-operator calls';

sub twice($x is rw) { $x = $x * 2 }
multi infix:<*>(V $a, V $b) {
    my $p = $a.n;
    twice($p);
    V.new(n => $p * $b.n)
}
class Mul { method mul($a, $b) { $a * $b } }
my $m = Mul.new;
my $out;
$out = $m.mul(V.new(n => 3), V.new(n => 4)) for ^20;
is $out.n, 24, 'an rw parameter written in the operator lands in its local';
is $m.mul(6, 7), 42, 'the core candidate still serves Ints';

my $seen = 0;
multi infix:<->(V $a, V $b) { $seen = $a.n - $b.n; V.new(n => $seen) }
class Sub { method sub($a, $b) { $a - $b } }
Sub.new.sub(V.new(n => 9), V.new(n => 4)) for ^20;
is $seen, 5, 'a free-variable write in the operator reaches the mainline';
