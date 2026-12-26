use Test;
use NativeCall;

# A constant that holds a type object with a role mixed in names a type.

plan 4;

constant strings = CArray[Str];
class Holder { has strings $.p; }
is Holder.new.p.^name, CArray[Str].^name, 'the attribute defaults to the type';
is Holder.new(p => CArray[Str].new('a')).p.elems, 1, '... and takes an instance';

constant Marked = (Int but role { });
class Other { has Marked $.p }
nok Other.new.p.defined, 'a type object with a role of one\'s own';

sub f(strings $x) { $x.elems }
is f(CArray[Str].new('a', 'b')), 2, 'as the type of a parameter';
