use Test;
use lib $?FILE.IO.parent(2).child("lib-file-scalars");

# A module's file variable bound to a typed container obeys the container's
# type in the subs of the module, whatever a block of the sub or the program
# calls by the same name.

use BoundTypedFileVariables;

my Str @a = "p";
my Str @b = "p";
my Rat %f = p => 1.5;
my Str @j = "p";

plan 26;

for 1, 2 -> $call {
    is assign-after-a-loop(), 'Array[Int].new(5)', "call $call: refused after a loop with a variable of the name";
    is assign-other(), 'Array[Int].new(5)', "call $call: refused";
    is assign-same(), 'Array[Int].new(7, 8)', "call $call: taken";
    is assign-in-a-closure(), 'Array[Int].new(5)', "call $call: refused in a closure";
    is assign-after-a-bind(), '["u", 2]', "call $call: bound to an untyped one first";
    is assign-hash(), '(my Int % = :a(5))', "call $call: hash refused";
    is assign-keyed-hash(), '(my Int %{Str} = :q(7))', "call $call: hash with a key type";
    is assign-our(), 'Array[Int].new(5)', "call $call: our variable";
    is our-in-a-block(), 'Array[Str].new("a", "b")Array[Int].new(5)', "call $call: our variable of a block";
    is assign-untyped(), '["q", 1]', "call $call: bound to an untyped array";
}
is @a.raku, 'Array[Str].new("p")', 'the variables of the program';
is @b.raku, 'Array[Str].new("p")', 'an array';
is %f.raku, '(my Rat % = :p(1.5))', 'a hash';
is @j.raku, 'Array[Str].new("p")', 'an array';
throws-like { @a = 1, 2 }, X::TypeCheck::Assignment, 'its own type is checked';
lives-ok { @a = "x", "y" }, 'and lets its own values in';
