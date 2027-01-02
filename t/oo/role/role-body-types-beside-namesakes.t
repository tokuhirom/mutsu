use Test;

# The types and constants that a role's body declares are what its methods and
# subs mean by the names, also when the body has subs of its own, when a
# variable of the body has the name of a type, and beside the file's namesakes.

plan 16;

role Local { }
class Kind { method w { 'file' } }
my \term = 9;
class E { }

role WithArgument[Str :$name] {
    my role Local { method greeting { 'hello' } }
    multi sub read($v where * !~~ Local) { 'other' }
    multi sub read(Local $v) { 'local' }
    method wrap($v) { $v does Local }
    method greet(Local $v) { $v.greeting }
    method go($v) { read($v) }
}
class A does WithArgument[name => 'a'] { }
{
    my $a = A.new;
    my $wrapped = $a.wrap(E.new);
    is $a.greet($wrapped), 'hello', 'a method takes the role of the body';
    is $a.go($wrapped), 'local', 'so does a sub';
    is $a.go(E.new), 'other', 'which refuses another value';
    nok $wrapped ~~ Local, "the file's role is another one";
}

role Namesakes {
    my role Mark { }
    my class Kind { method w { 'body' } }
    my $Mark = 7;
    my $Kind = 5;
    sub mark(Mark $v) { $Mark++; 'mark' }
    multi sub kind($) { 'any' }
    multi sub kind(Kind $v) { "$v.w() $Kind" }
    method mark($v) { $v does Mark; mark($v) }
    method kind { kind(Kind.new) }
    method count { $Mark }
}
class B does Namesakes { }
is B.mark(E.new), 'mark', 'a role beside a variable of its name';
is B.count, 8, 'the variable is written';
is B.kind, 'body 5', 'a class beside a variable of its name';

role Terms {
    my \term = 4;
    my $q = 1;
    sub f { $q + term }
    method m { f() + term }
}
class C does Terms { }
is C.m, 9, 'a term';

role Constants {
    my constant K = 4;
    my $q = 1;
    sub f { $q + K }
    method m { f() + K }
}
class D does Constants { my $z = 1; method z { $z } }
is D.m, 9, 'a constant';
is D.z, 1, 'beside a variable of the class';

role Enums {
    my enum Colour <red green>;
    my $q = 1;
    sub f { green }
    method m { f().key ~ green.value ~ Colour.^name }
}
class F does Enums { }
like F.m, /^ green1 .* Colour $/, 'an enum';

role Subsets {
    my subset Positive of Int where * > 0;
    my $q = 1;
    sub f(Positive $x) { $q + $x }
    method m(Positive $x) { f($x) }
}
class G does Subsets { }
is G.m(3), 4, 'a subset';
dies-ok { G.m(-3) }, 'which refuses a value';

role Typed {
    my Int $n = 1;
    my Int @n = 1;
    my Int %n;
    sub f { $n + @n + %n }
    method scalar { f; $n = 'x' }
    method array { f; @n.push: 'x' }
    method hash { f; %n<a> = 'x' }
}
class H does Typed { }
dies-ok { H.scalar }, 'the type of a scalar';
dies-ok { H.array }, 'the element type of an array';
dies-ok { H.hash }, 'the element type of a hash';
