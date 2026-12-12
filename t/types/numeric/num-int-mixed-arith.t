use Test;

# `Num` mixed with `Int` under `+`, `-` and `*` answers in `Num`, in a method
# body (the opcode path) as well as at top level, and a user `infix:<+>`
# still overrides it.

plan 12;

class C {
    has @.n = 1.5e0, 2.5e0;
    has @.i = 2, 3;
    method sum()  { my $s = 0; $s += self.n[$_] + self.i[$_] for ^2; $s }
    method diff() { self.n[0] - self.i[0] }
    method rdiff() { self.i[1] - self.n[1] }
    method prod() { self.n[1] * self.i[1] }
    method rprod() { self.i[0] * self.n[0] }
}
my $c = C.new;
is $c.sum, 9e0, 'Num + Int accumulates';
isa-ok $c.sum, Num, 'and stays a Num';
is $c.diff, -0.5e0, 'Num - Int';
is $c.rdiff, 0.5e0, 'Int - Num';
is $c.prod, 7.5e0, 'Num * Int';
is $c.rprod, 3e0, 'Int * Num';
isa-ok $c.rprod, Num, 'Int * Num is a Num';

my $big = 2**62;
my $n = 0.5e0;
is $n + $big, $big.Num + 0.5e0, 'a large Int widens as .Num does';
my $neg = -7;
is $neg * $n, -3.5e0, 'negative Int * Num';
is (1e0 + True), 2e0, 'Num + Bool';

{
    sub infix:<+>(Num $a, Int $b) { "user:$a,$b" }
    my $x = 1.5e0;
    my $y = 2;
    is $x + $y, 'user:1.5,2', 'a user infix:<+> still overrides Num + Int';
}
my $x = 1.5e0;
is $x + 2, 3.5e0, 'and the override is lexical';
