use Test;

# `.^name` of a plain built-in value is answered in the VM's caret-name lane,
# not through the by-name dispatcher (#20195). Every answer is rakudo's;
# checked against it.

plan 30;

is 42.^name, 'Int', 'Int';
is (2 ** 70).^name, 'Int', 'a big Int';
is 1e0.^name, 'Num', 'Num';
is 1.5.^name, 'Rat', 'Rat';
is FatRat.new(1, 3).^name, 'FatRat', 'FatRat';
is (1 + 2i).^name, 'Complex', 'Complex';
is 'a'.^name, 'Str', 'Str';
is True.^name, 'Bool', 'Bool';
is (1, 2).^name, 'List', 'List';
is [1, 2].^name, 'Array', 'Array';
is { a => 1 }.^name, 'Hash', 'Hash';
is (1..2).^name, 'Range', 'Range';
is (1..^3).^name, 'Range', 'an excluding Range';
is <a b>.Set.^name, 'Set', 'Set';
is <a b>.Bag.^name, 'Bag', 'Bag';
is (a => 1).^name, 'Pair', 'Pair';
is (1, 2).Seq.^name, 'Seq', 'Seq';
is (1, 2).Slip.^name, 'Slip', 'Slip';
is v1.2.^name, 'Version', 'Version';

my @a;
is @a.^name, 'Array', 'an @-variable';
my Int @t;
is @t.^name, 'Array[Int]', 'a typed Array';
my %h;
is %h.^name, 'Hash', 'a %-variable';
my %th{Int};
is %th.^name, 'Hash[Any,Int]', 'an object Hash';
my $x = 5;
is $x.^name, 'Int', 'through a scalar';

is (5 but True).^name, 'Int+{<anon|1>}', 'a mixin keeps its composed name';
class C { }
is C.new.^name, 'C', 'a user instance';
is Int.^name, 'Int', 'a type object';

# A raw VM collection names its BOOT type: t/vm/nqp-vm-collection-repr.t.
is Hash.^name, 'Hash', 'a builtin type object';

my $proc = run $*EXECUTABLE, '-e', 'my $n = 0; for ^3 { $n += 42.^name.chars + "x".^name.chars + (1, 2).^name.chars }',
    :err, :out, :env(%*ENV, MUTSU_VM_STATS => 1);
my $err = $proc.err.slurp(:close);
$proc.out.slurp(:close);
ok $err.contains('[mutsu vm-stats]'), 'the stats report ran';
nok $err.contains('/^name='), 'no by-name dispatch site is reached for ^name';
