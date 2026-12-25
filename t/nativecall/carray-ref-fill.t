use Test;
use NativeCall;

# A CArray of references keeps, per slot, the address C reads, the memory that
# address points at, and the object a read answers. A store writes all three in
# one step; these are the cases where they could come apart.

plan 16;

sub as-c($array, $type) { nativecast($type, nativecast(Pointer, $array)) }

my $s = CArray[Str].new;
$s[$_] = "w$_" for ^100;
is $s.elems, 100, 'a long fill keeps every element';
is $s.list.join(','), (^100).map({ "w$_" }).join(','), '... in order';
is as-c($s, CArray[Str])[99], 'w99', '... and C reads the last one';

# A slot rewritten many times.
my $r = CArray[Str].new('a', 'b', 'c');
$r[1] = "turn $_" for ^500;
is $r[1], 'turn 499', 'the last of many stores is what a read answers';
is as-c($r, CArray[Str])[1], 'turn 499', '... and what C reads';
is $r[0] ~ $r[2], 'ac', '... with the neighbours untouched';

# Str to undefined and back.
$r[1] = Str;
nok $r[1].defined, 'a type object empties the slot';
nok as-c($r, CArray[Str])[1].defined, '... for C as well';
$r[1] = 'back';
is $r[1], 'back', '... and the slot takes a string again';

# First store past the start.
my $g = CArray[Str].new;
$g[20] = 'far';
is $g.elems, 21, 'a first store past the start grows the array to it';
is $g[20], 'far', '... holding the element';

# Two arrays, and the object identity of an element.
my $x = CArray[Str].new;
my $y = CArray[Str].new;
$x[0] = 'x';
$y[0] = 'y';
is $x[0] ~ $y[0], 'xy', 'two arrays do not share their tables';
my $inner = CArray[int32].new(1, 2);
my $o = CArray[CArray[int32]].new;
$o[0] = $inner;
$inner[1] = 9;
is $o[0][1], 9, 'a nested array is the same object';

# A view writes the memory it was cast from.
my $view = as-c($s, CArray[Str]);
$view[3] = 'through';
is $view[3], 'through', 'a store into a cast array';
is as-c($s, CArray[Str])[3], 'through', '... writes the memory it was cast from';

# An array type whose class gains a `new` after `.new` has run.
sub make { CArray[uint16].new }
make() for ^3;
class Mine is CArray[uint16] { method new { my $c = callsame; $c } }
is Mine.new.^name ~ make().^name, 'MineNativeCall::Types::CArray[uint16]',
    'a subclass with its own new does not change the parent';
