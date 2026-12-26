use v6;
use Test;

# A missing method of an instance of a list class names that class.
plan 8;

sub message(&code) { code(); CATCH { default { return .message } }; 'no error' }

class Stack is Array { method peek { self[*-1] } }
class Row   is List  { }
class Ints  is Array[Int] { }

like message({ Stack.new(1).frobnicate }), /"'frobnicate' for invocant of type 'Stack'"/, 'is Array';
like message({ Row.new(1).frobnicate }),   /"for invocant of type 'Row'"/, 'is List';
like message({ Ints.new(1).frobnicate }),  /"for invocant of type 'Ints'"/, 'is Array[Int]';
my $s = Stack.new(1, 2);
like message({ $s.frobnicate }), /"for invocant of type 'Stack'"/, 'through a variable';
like message({ $s.peak }), /"peek"/, 'the tip knows the methods of the class';
like message({ $s.pusj(3) }), /"for invocant of type 'Stack'"/, 'close to an inherited method';
is message({ $s.sort({ die 'inner' }).sink }), 'inner', 'an error of a block is untouched';
is $s.elems, 2, 'the list is unchanged';
