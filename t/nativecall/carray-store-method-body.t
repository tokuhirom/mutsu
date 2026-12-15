use Test;
use NativeCall;

plan 8;

# A CArray element store runs NativeCall's ASSIGN-POS, a body of nqp ops
# alone; many stores in a row must each land in their own slot.
my @w = <a b c d e f g h>;
my $s = CArray[Str].new;
$s[$_ % 8] = @w[($_ + 3) % 8] for ^40;
is $s.elems, 8, 'CArray[Str] grew to the highest index stored';
is $s[0], 'd', 'last store to slot 0 wins';
is $s[7], 'c', 'last store to slot 7 wins';
$s[2] = Str;
ok $s[2] === Str, 'storing a type object stores NULL';

my $n = CArray[num64].new;
$n[$_] = $_ * 0.5e0 for ^5;
is-deeply $n.list, (0e0, 0.5e0, 1e0, 1.5e0, 2e0), 'CArray[num64] stores Nums';
$n[1] = 3;
is $n[1], 3e0, 'an Int stored into CArray[num64] is coerced';

my $i = CArray[int32].new;
$i[$_] = $_ * 3 for ^4;
is-deeply $i.list, (0, 3, 6, 9), 'CArray[int32] stores Ints';

my $k = 2;
$i[$k] = 42;
is $i[2], 42, 'an index held in a variable';
