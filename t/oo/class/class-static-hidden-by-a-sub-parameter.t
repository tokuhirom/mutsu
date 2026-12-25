use v6;
use Test;

# The variables of a class body are around its subs, so a parameter of a sub
# hides the class's variable of the name, also from the second call on (#23925).

plan 9;

class A {
    sub rt($e) { $e ?? 'E' !! 'S' }
    sub rc($e is copy) { $e += 1; "$e" }
    sub cl($e) { my &f = { $e }; f() }
    method n($f) { rt($f) }
    method c($f) { rc($f) }
    method l($f) { cl($f) }
    my $e;
    method e { $e = 5; $e }
}
A.n(0); A.c(0); A.l(0);
is A.e, 5, 'the class variable';
is A.n(0), 'S', 'a plain parameter';
is A.c(0), '1', 'an `is copy` parameter';
is A.l(0), 0, 'a parameter read by a closure';
is A.e, 5, 'the class variable is untouched';

class B {
    sub push-to(@e) { @e.push('x'); @e.elems }
    sub store-to(%e) { %e<a> = 'x'; %e.elems }
    method a(@f) { push-to(@f) }
    method h(%f) { store-to(%f) }
    my Int @e; my Int %e;
    method fill { @e.push(5); %e<b> = 5; @e.elems }
}
is B.a([]), 1, 'an array parameter does not take the type of the class variable';
B.fill;
is B.a(['a']), 2, '... after the class variable was filled';
is B.h({}), 1, 'a hash parameter';
is B.fill, 2, 'the typed class array is its own';
