use Test;
use NativeCall;

# ADR-22471 amendment 1: a typed CArray element store (D5) and
# `CArray[T].new()` (D6) are answered by the VM. They must do what the pinned
# roles' `ASSIGN-POS` and the CArray class's `new` do, and step aside for a
# value that needs a coercion, a subclass's own `ASSIGN-POS` or `new`.

plan 16;

my $n = CArray[num64].new;
is $n.^name, 'NativeCall::Types::CArray[num64]', 'new() makes the parameterization';
is $n.elems, 0, 'and it is empty';
ok $n ~~ CArray[num64], 'and it matches its type';
$n[0] = 1e0;
$n[2] = 3e0;
is $n.list, (1e0, 0e0, 3e0), 'num stores; a store past the end grows the array';
is ($n[1] = 2.5e0), 2.5e0, 'the assignment answers the value';
$n[0] = 7;
is $n[0], 7e0, 'an Int into a num array is coerced';
my int $k = 1;
$n[$k] = 4e0;
is $n[1], 4e0, 'a native int index';

my $i = CArray[int32].new;
$i[0] = 5;
$i[1] = -7;
$i[2] = '12';
is $i.list, (5, -7, 12), 'int stores, a Str coerced';
my $u = CArray[uint8].new;
$u[0] = 255;
$u[1] = 256;
is $u.list, (255, 0), 'uint8 stores wrap';

my $s = CArray[Str].new;
$s[0] = 'ab';
$s[1] = Str;
is $s[0], 'ab', 'a Str store';
nok $s[1].defined, 'a type object stores a NULL';
my $x = 'q';
$s[2] = $x;
$x = 'z';
is $s[2], 'q', 'the store takes the value, not the container';

my $stored = '';
class MyStore is CArray[int32] { method ASSIGN-POS($i, $v) { $stored = "$i=$v" } }
MyStore.new[0] = 3;
is $stored, '0=3', "a subclass's own ASSIGN-POS runs";
my $called = False;
class MyNew is CArray[int32] { method new() { $called = True; callsame } }
my $m = MyNew.new;
ok $called, "a subclass's own new runs";
is $m.^name, 'MyNew', 'and makes the subclass';
is CArray[int32].new(1, 2, 3).list, (1, 2, 3), 'new with values still fills the array';
