use Test;

# An array changed through the name-keyed lane (`cas`, a push from several
# threads), and a closure or an imported family with a wrapper or a role,
# concern the code that uses them and no other (ADR-23783 D1).
# An unlocked push from several threads is mutsu's own promise (ADR-0068).

plan 12;

constant N = 2000;

my @lane;
my @plain = ^8;
sub sum-plain { my $s = 0; for ^N -> $i { $s = $s + @plain[$i % 8] }; $s }
sub sum-param(@a) { my $s = 0; for ^N -> $i { $s = $s + @a[$i % 8] }; $s }
sub fill(@a) { for ^N -> $i { @a.push($i) }; @a.elems }
constant SUM = (^N).map(* % 8).sum;

is sum-plain(), SUM, 'reads of an array in a hot loop';
await (^4).map: { start { @lane.push($_) for ^100 } };
is @lane.elems, 400, 'pushes of four threads all arrive';
@lane.push('last');
is @lane[*-1], 'last', 'a later push is read back';
is sum-param(@lane), (^N).map({ @lane[$_ % 8] }).sum, 'a hot loop reads the shared array';
is sum-plain(), SUM, 'and the other array still';
is sum-param(@plain), SUM, 'also through a parameter';
is fill([]), N, 'a hot push loop';

my %counts;
await (^4).map: -> $t { start { %counts{$t} = $t * 2 } };
is %counts{^4}.sum, 12, 'a hash four threads stored into';

sub apply(&code) { my $s = 0; for ^N -> $i { $s = $s + code($i) }; $s }
my &add  = -> $x { $x + 1 };
my &other = -> $x { $x + 1 };
is apply(&add), (1..N).sum, 'a short closure in a hot loop';
sub wrapped($x) { $x + 1 }
&wrapped.wrap(-> $x { 0 });
is apply(&wrapped), 0, 'a wrapped routine runs its wrapper';
is apply(&other), (1..N).sum, 'a closure beside it runs as before';
my &mixed = &add but role { method CALL-ME($x) { 2 } };
is apply(&mixed), 2 * N, 'a closure with a role answers through the role';
