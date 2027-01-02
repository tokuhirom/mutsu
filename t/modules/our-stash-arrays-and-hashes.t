use Test;
use lib $*PROGRAM.parent(2).add("lib");

# `@OUR::v` and `%OUR::h` are containers of the package the code is written
# in, also when the program has an `our` variable of the same name.

plan 29;

our @v = 23, 24;
our %h = q => 5;
our $s = 50;
our @w = 1,;

use OurStashNames;

is osn-array, '[1, 2]', 'an array of a module file';
is osn-hash, '{:z(1)}', 'a hash of a module file';
is osn-push, '[1, 2, 3]', 'a push reaches the array of the module';
is osn-loop, '[1, 2, 3]', 'a for loop';
is osn-text, '1 2 3', 'an interpolation';
is osn-symbolic, '[1, 2, 3]{:z(1)}', 'the symbolic names';
is osn-eval, '[1, 2, 3]', 'an EVAL';
is @v.raku, '[23, 24]', 'the array of the program is left alone';

module M {
    our @v = 3, 4;
    our %h = b => 2;
    our sub read { @OUR::v.raku }
    our sub elem { @OUR::v[0]++; @v.raku }
    our sub both { (|@OUR::v, +@OUR::v).raku }
    our sub by-default(@a = @OUR::v) { @a.raku }
    our sub threaded { start { @OUR::v.raku }.result }
    our sub undeclared { @OUR::w.raku }
    our sub drop { %OUR::h<b>:delete; %h.elems }
    our sub call(&c) { c() }
    our sub rebind { @OUR::v := [7, 8]; @OUR::v.raku }
}
is M::read(), '[3, 4]', 'an array of a module block';
is M::elem(), '[4, 4]', 'an element';
is M::both(), '(4, 4, 2)', 'a slip and a count';
is M::by-default(), '[4, 4]', 'a default of a parameter';
is M::threaded(), '[4, 4]', 'another thread';
is M::undeclared(), 'Any', "the program's array is not the module's";
is M::drop(), 0, 'an element deleted from the hash';
is M::call({ @OUR::v.raku }), '[23, 24]', 'a block of the program that a module calls';
is M::call({ $OUR::s }), 50, 'the same with a scalar';
is M::rebind(), '[7, 8]', 'a bind';
is @M::v.raku, '[7, 8]', 'the bind is seen from outside';
is %h.raku, '{:q(5)}', 'the hash of the program is left alone';

class A {
    our @v = 2;
    our %h = c => 3;
    method read { @OUR::v.raku ~ %OUR::h.raku }
    method push { @OUR::v.push: 3; @v.raku }
    method symbolic { ::('@OUR::v').raku }
    method none { $OUR::s // 'none' }
    method block { -> { @OUR::v.raku } }
}
class B is A {
    our @v = 5;
    method outer { A.block.() }
}
is A.read, '[2]{:c(3)}', 'a method reads the containers of its class';
is A.push, '[2, 3]', 'a method pushes';
is A.symbolic, '[2, 3]', 'a symbolic name in a method';
is A.none, 'none', "the program's scalar is not the class's";
is B.read, '[2, 3]{:c(3)}', 'an inherited method means its own class';
is B.outer, '[2, 3]', 'a block of a method, called in another class';
is B::<@v>.raku, '[5]', 'the array of the subclass is left alone';

is @OUR::v.raku, '[23, 24]', 'the program itself';
is ::('@OUR::zz').^name, 'Failure', 'a name the package does not have';
