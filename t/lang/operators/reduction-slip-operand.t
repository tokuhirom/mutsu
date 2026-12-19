use Test;

# A `|` operand of a reduction (`[*] |@l`) is the prefix slip, compiled as one
# `MakeSlip` instead of a `slip(...)` call.

plan 10;

my @l = 1, 2, 3, 4;
is ([*] |@l), 24, 'a slipped array';
is ([+] |@l, 10), 20, 'a slipped array followed by an item';
is ([~] |<a b>, |<c d>), 'abcd', 'two slipped lists';

my $x = [1, 2, 3];
is ([*] |$x), 6, 'a slipped itemized array flattens';
is ([*] |(1..4).map(* * 2)), 384, 'a slipped Seq';

my @e;
is ([*] |@e), 1, 'a slipped empty array gives the identity';
is ([+] |()), 0, 'a slipped empty list gives the identity';

my %h = a => 1;
is ([+] |%h.values, 2), 3, 'slipped hash values';

sub f() { 2, 3 }
is ([*] |f()), 6, 'a slipped call result';

my $calls = 0;
for ^5 { $calls += [*] |@l }
is $calls, 120, 'in a loop';
