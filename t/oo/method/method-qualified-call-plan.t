use Test;

# A repeated qualified call (`self.A::m`) runs through the method's call
# plan; each case runs many times so the plan is decided and replayed.

plan 8;

class A {
    has $.count = 0;
    method m($x) { $x + 1 }
    method bump($by) { $!count += $by; $!count }
    method kind($x) { $x.^name }
    method chain($x) { "A($x)" }
}
class B is A {
    method chain($x) { "B(" ~ callsame() ~ ")" }
    method via-m($x) { self.A::m($x) }
    method via-bump($by) { self.A::bump($by) }
    method via-kind($x) { self.A::kind($x) }
    method via-chain($x) { self.A::chain($x) }
}
class C is B {
    method chain($x) { "C(" ~ callsame() ~ ")" }
    method via-b-chain($x) { self.B::chain($x) }
}

my $b = B.new;
my $sum = 0;
$sum += $b.via-m($_) for ^200;
is $sum, (1..200).sum, 'qualified call returns the method result on every call';

my $last;
$last = $b.via-bump(2) for ^100;
is $last, 200, 'attribute writes in a qualified method land on the receiver';
is $b.count, 200, 'the receiver sees the attribute after the loop';

my @kinds;
for ^50 { @kinds.push: $b.via-kind(1); @kinds.push: $b.via-kind('x') }
is @kinds.unique.join(','), 'Int,Str', 'argument types that alternate pick their own plan';

my @chains;
@chains.push: $b.via-chain($_) for ^30;
is @chains[29], 'A(29)', 'a qualified call skips the receiver class override';

my $c = C.new;
my @c-chains;
@c-chains.push: $c.via-b-chain($_) for ^30;
is @c-chains[29], 'B(A(29))', 'callsame in a qualified method follows the qualifier chain';

my $fresh = B.new;
$fresh.via-bump(1) for ^40;
is $fresh.count, 40, 'a second instance keeps its own attributes';
is $b.count, 200, 'the first instance is unchanged';
