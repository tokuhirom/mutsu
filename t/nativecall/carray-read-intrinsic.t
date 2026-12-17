use Test;
use NativeCall;

# ADR-22471 D2: `$c[$i]` on a typed CArray with an Int index is answered by
# the VM when the subscript resolves NativeCall's imported family. It must
# answer what the family's `AT-POS` answers, and step aside for a subclass
# with its own `AT-POS` and for a user `postcircumfix:<[ ]>` in scope.

plan 14;

my $n = CArray[num64].new;
$n[0] = 1e0; $n[1] = 2.5e0; $n[2] = 3e0;
is $n[1], 2.5e0, 'num64 element';
my int $i = 2;
is $n[$i], 3e0, 'a native int index';
is $n[7], 0e0, 'past the end reads zero';
is $n.elems, 3, 'and the read does not grow the array';
my $r := $n[1];
is $r.VAR.^name, 'NumPosRef', 'the element is a native reference';
$r = 9e0;
is $n[1], 9e0, 'a write through it lands in the array';
is CArray[int32].new(1, 2, -3)[2], -3, 'int32 element';
is CArray[uint8].new(250, 1)[0], 250, 'uint8 element';
is-deeply $n[0, 1], (1e0, 9e0), 'a list index still slices';
is $n[*-1], 3e0, 'a WhateverCode index still works';
is CArray[Str].new('a', 'b')[1], 'b', 'a Str CArray is not a typed numeric one';

class MyC is CArray[num64] { method AT-POS($i) { 42e0 } }
is MyC.new[0], 42e0, 'a subclass with its own AT-POS keeps it';
{
    sub postcircumfix:<[ ]>($a, $i) { 'mine' }
    is $n[1], 'mine', 'a user postcircumfix in scope wins';
}
is $n[1], 9e0, 'and outside its scope the array answers again';
