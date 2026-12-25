use v6;
use Test;

# The argument of `is default(EXPR)` on a variable is a compile-time value, so
# an `ENTER` of the scope finds the variable made (#23988).

plan 31;

constant C = 7;
enum E <x y>;
class K { has $.v = 13 }
sub five { 5 }

{
    my $a is default(C);
    ENTER { $a = 42 }
    is $a, 42, 'a constant: ENTER assigns the variable';
    $a = Nil;
    is $a, 7, 'and Nil restores the constant';
}
{
    my $a is default(y);
    ENTER { $a = x }
    is $a, x, 'an enum value';
}
{
    my $a is default(K);
    ENTER { $a = 42 }
    is $a, 42, 'a class of the program';
}
{
    my $a is default(Int);
    ENTER { $a = 42 }
    is $a, 42, 'a core type';
}
{
    my $a is default(-1);
    ENTER { $a = 42 }
    is $a, 42, 'an expression';
}
{
    my $a is default(five);
    ENTER { $a = 42 }
    is $a, 42, 'a call';
}
{
    my @a is default(C);
    ENTER { @a[1] = 42 }
    is-deeply (@a[0], @a[1]), (7, 42), 'an array';
}
for ^2 {
    my $a is default(C);
    is $a, 7, "round $_ of a loop has a variable of its own";
    ENTER { $a = 7 }
    $a = 1;
}
{
    sub f { my $a is default(C); ENTER { $a = 42 }; $a }
    is f(), 42, 'in a routine';
}
is EVAL('constant D = 3; my $a is default(D); ENTER { $a = 9 }; $a'), 9, 'in an EVAL';

# One evaluation for all entries of the scope.
{
    sub scalar { my $a is default(rand); $a }
    is scalar(), scalar(), 'one value for all calls: scalar';
    sub array { my @a is default(rand); @a[0] }
    is array(), array(), 'array';
    sub hash { my %a is default(rand); %a<k> }
    is hash(), hash(), 'hash';
    my class M { method m { my $a is default(rand); $a } }
    is M.m, M.m, 'a method';
    sub shared { my $a is default([1, 2]); $a.push(3); $a.elems }
    shared();
    is shared(), 4, 'the calls share the object';
}

# A variable has no run-time value yet.
{
    my $v = 3;
    my $a is default($v);
    ok $a === Any, 'a variable assigned at run time';
    sub f($p) { my $a is default($p); $a }
    ok f(3) === Any, 'a parameter';
}
throws-like 'sub f { my $a is default(die "no"); 1 }; f()', Exception, 'an exception is a compile-time one', message => /no/;

# What the argument may name.
{
    my class A {
        constant Z = 4;
        sub h { 6 }
        method z { 8 }
        method constant { my $a is default(Z); $a }
        method routine { my $a is default(h()); $a }
        method self-type { my $a is default(A); $a }
        method class { my $a is default(::?CLASS); $a }
        method own-method { my $a is default(A.z); $a }
    }
    is A.constant, 4, "a constant of the class";
    is A.routine, 6, "a routine of the class";
    ok A.self-type === A, 'the class itself';
    ok A.class === A, '::?CLASS';
    is A.own-method, 8, 'a method of the class';
}
{
    my role R[::T] { method m { my $a is default(T); $a } }
    ok R[Int].new.m === Int, 'a type parameter';
    my role S { method m { my $a is default(::?CLASS); $a } }
    my class B does S { }
    ok B.m === B, '::?CLASS in a role';
    sub f(::T $v) { my $a is default(T); $a }
    ok f(3) === Int, 'a type capture';
}
module M {
    sub h { 4 }
    constant Z = 5;
    our sub f { my $a is default(h() + Z); $a }
}
is M::f(), 9, 'what a module declares';
is (my $e is default(C)), 7, 'a declaration in an expression';
{
    my $a is default(K.new);
    is $a.v, 13, 'an object';
}
