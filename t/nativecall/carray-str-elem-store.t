use Test;
use NativeCall;

# `$carray[$i] = $v` on a CArray that holds references.

plan 14;

my $s = CArray[Str].new;
for <foo bar baz>.kv -> $i, $w { $s[$i] = $w.Str }
is $s.elems, 3, 'the array grows as it is written';
is $s.list.join(' '), 'foo bar baz', 'every element reads back';
is ($s[1] = 'qux'), 'qux', 'the assignment answers the value';
is $s[1], 'qux', 'an element can be replaced';

my $as-c = nativecast(CArray[Str], nativecast(Pointer, $s));
is $as-c[0], 'foo', 'C sees the string stored';
is $as-c[1], 'qux', '... and the replaced one';

$s[5] = 'far';
is $s.elems, 6, 'a store past the end grows the array';
nok $s[4].defined, '... the slots between are undefined';
is $s[5], 'far', '... and the element is there';

$s[0] = Str;
nok $s[0].defined, 'a type object stores NULL';

dies-ok { $s[2] = "a\0b" }, 'a string holding a NUL is refused';
is $s[2], 'baz', '... and the slot keeps its value';

my $inner = CArray[int32].new(7, 8);
my $outer = CArray[CArray[int32]].new;
$outer[0] = $inner;
is $outer[0][1], 8, 'a nested CArray is an element';

my $p = CArray[Pointer].new;
$p[0] = Pointer.new(16);
is +$p[0], 16, 'a Pointer is an element';
