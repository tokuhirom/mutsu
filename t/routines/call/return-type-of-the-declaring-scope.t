use Test;

# The return type of a routine is the type its name means where the routine is
# declared. A block that calls it may declare another type of that name (#24591).

plan 15;

my class A { method where { 'outer' } }
my role R { }
my class Does does R { }
my class Child is A { }
my enum E <a b>;
my subset S of Int;
my role P[::T] { }
my class DoesP does P[Int] { }

sub arrow(--> A) { A.new }
sub with-returns() returns A { A.new }
my A sub prefixed() { A.new }
sub definite(--> A:D) { return A.new }
multi several(Int $ --> A) { A.new }
multi several(Str $ --> A) { A.new }
sub child(--> A) { Child.new }
sub a-role(--> R) { Does.new }
sub an-enum(--> E) { b }
sub a-subset(--> S) { 3 }
sub array-of(--> Array[A]) { my A @a = A.new; @a }
sub positional(--> Positional[A]) { my A @a = A.new; @a }
sub hash-of(--> Hash[A]) { my A %h = k => A.new; %h }
sub parameterized(--> P[Int]) { DoesP.new }
sub wrong(--> A) { 3 }

{
    my class A { method where { 'inner' } }
    my role R { }
    my enum E <c d>;
    my subset S of Str;
    my role P[::T] { }

    is arrow().where, 'outer', '-->';
    nok arrow() ~~ A, '... and the block still means its own type';
    is with-returns().where, 'outer', 'returns';
    is prefixed().where, 'outer', 'my A sub';
    is definite().where, 'outer', 'A:D and return';
    is several(1).where, 'outer', 'a multi';
    is child().where, 'outer', 'a subclass';
    lives-ok { a-role() }, 'a role';
    is an-enum().key, 'b', 'an enum';
    is a-subset(), 3, 'a subset';
    is array-of()[0].where, 'outer', 'Array[A]';
    is positional()[0].where, 'outer', 'Positional[A]';
    is hash-of()<k>.where, 'outer', 'Hash[A]';
    lives-ok { parameterized() }, 'a parameterized role';
    throws-like { wrong() }, X::TypeCheck::Return, 'another value is refused';
}
