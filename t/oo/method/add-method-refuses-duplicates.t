use Test;

# `^add_method` refuses a name the type has a method for already (#23977).

plan 13;

class A { method two() { 1 }; method !p() { 1 } }
throws-like { A.^add_method('two', method () { 10 }) }, X::Method::Duplicate,
    'a declared method', method => 'two', typename => 'A',
    message => "Package 'A' already has a method 'two' (did you mean to declare a multi method?)";
is A.new.two, 1, '... stays';
throws-like { A.HOW.add_method(A, 'two', method () { 10 }) }, X::Method::Duplicate, 'through the HOW';

A.^add_method('added', method () { 2 });
throws-like { A.^add_method('added', method () { 3 }) }, X::Method::Duplicate, 'a method added before';
is A.new.added, 2, '... stays';

dies-ok { A.^add_private_method('p', method () { 10 }) }, 'a private method';

grammar G { token two { a } }
throws-like { G.^add_method('two', token { b }) }, X::Method::Duplicate, 'a token of a grammar';

class P { method two() { 1 } }
class C is P { }
C.^add_method('two', method () { 10 });
is C.new.two, 10, 'a method of a parent can be overridden';

class M { multi method two() { 1 } }
M.^add_multi_method('two', method ($x) { 10 });
M.^compose;
is M.new.two, 1, 'a multi candidate can be added';
is M.new.two(3), 10, '... and is called';

my $t := Metamodel::ClassHOW.new_type(:name<Z>);
$t.^add_method('x', method () { 1 });
throws-like { $t.^add_method('x', method () { 2 }) }, X::Method::Duplicate, 'on a type that is being built';
$t.^compose;
is $t.x, 1, '... which keeps the first';

{
    my class L { method two { 5 } }
    throws-like { L.^add_method('two', method () { 6 }) }, X::Method::Duplicate, 'a lexical class', typename => 'L';
}
