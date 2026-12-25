use Test;

# `handles TypeObject` forwards what the type can do and the class cannot,
# asked when the call is made (https://github.com/tokuhirom/mutsu/issues/23907).

plan 31;

{
    my class A { has $.a handles Str }
    my $a = A.new(a => "xy");
    is $a.uc, 'XY', 'a method of a built-in type';
    is $a.chars, 2, '... another';
    is $a.substr(0, 1), 'x', '... with an argument';
    is $a."lc"(), 'xy', '... called by name';
    is $a.?uc, 'XY', '... with .?';
    like $a.Str, /^ 'A<' /, 'a method every object has is its own';
    is $a.can('uc').elems, 0, '.can does not see it';
    throws-like { $a.nosuch }, X::Method::NotFound, 'a method the type lacks';
    throws-like { A.uc }, Exception, message => /'Cannot look up attributes in a'/, 'on the type object';
}

{
    my class D { method x { 1 }; method elems { 7 }; method D { 9 } }
    my class E is D { method y { 2 } }
    my class A { has $.a handles E = E.new }
    is A.new.x, 1, 'a method the type inherits';
    is A.new.y, 2, 'its own method';
    is A.new.elems, 1, 'a method of Any wins';
    my class S { has $.a handles <D> = D.new }
    is S.new.D, 9, 'a word names a method, not the type of that name';
    throws-like { S.new.x }, X::Method::NotFound, '... and forwards nothing else';
    my class L { has $.a handles (E, 'foo') = E.new }
    is L.new.x, 1, 'a type in a list';
    my class M { method foo handles E { E.new } }
    is M.new.x, 1, 'a type on a method';
}

{
    my class P { method uc { 'P' } }
    my class A is P { has $.a handles Str; method lc { 'own' } }
    my $a = A.new(a => 'x');
    is $a.uc, 'P', 'an inherited method wins';
    is $a.lc, 'own', "the class's own method wins";
    is $a.flip, 'x', 'the rest is forwarded';
}

{
    my class A { has $.a handles Str; method FALLBACK($name) { "fallback $name" } }
    my $a = A.new(a => 'x');
    is $a.uc, 'X', 'handles comes before FALLBACK';
    is $a.nosuch, 'fallback nosuch', 'FALLBACK gets the rest';
}

{
    my class A { has $.a handles Int; has $.b handles Str }
    my $a = A.new(a => 7, b => 'xyz');
    is $a.is-prime, True, 'the first of two types';
    is $a.ords, (55,), '... wins where both can';
}

{
    my role R { method x { 1 }; method y { 2 } }
    my class E does R { }
    my class A { has $.a handles R = E.new; method y { 3 } }
    is A.new.x, 1, 'the methods of a role';
    is A.new.y, 3, '... unless the class has its own';
}

module N { class D is export { method q { 8 } } }
{
    my class A { has $.a handles N::D = N::D.new }
    is A.new.q, 8, 'a qualified type name';
    my class B { has $.a handles IO::Path = '/tmp/x'.IO }
    is B.new.basename, 'x', 'a qualified built-in one';
}

{
    my class D { has $.x is rw = 3 }
    my class A { has $.a handles D = D.new }
    my $a = A.new;
    $a.x = 4;
    is $a.a.x, 4, 'an rw accessor is assignable';
}

throws-like 'class H1 { has $.a handles <uc uc> }', Exception,
    message => /"already has a method 'uc'"/, 'one name twice';
throws-like 'class H2 { method uc { 1 }; has $.a handles <uc> }', Exception,
    message => /"already has a method 'uc'"/, 'a name the class has a method of';
throws-like 'class H3 { has $.uc; has $.a handles <uc> }', Exception,
    message => /"already has a method 'uc'"/, 'a name the class has an accessor of';
