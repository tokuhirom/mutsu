use Test;

# `is default(...)` takes the value its argument has while the declaration is
# compiled, once (#24050).

plan 34;

{
    my $t = 5;
    my $x is default($t);
    is-deeply $x, Any, 'a variable: the static value of the scalar it names';
    my @a is default($t);
    is-deeply @a[2], Any, 'an array: the same for its elements';
    my %h is default($t);
    is-deeply %h<a>, Any, 'a hash: the same';
    my ($p is default($t), $q) = Nil, 2;
    is-deeply $p, Any, 'an element of a list declaration';
    my ($r, $s) is default($t);
    is-deeply $r, Any, 'a list declaration';
}

{
    my $t = 5;
    my class A { has $.x is default($t) }
    is-deeply A.new.x, Any, 'an attribute: the static value';
    is A.new(x => 3).x, 3, 'a given value wins';
    my class B { has @.x is default($t) }
    is-deeply B.new.x[3], Any, 'an array attribute';
    my class C { has ($.x, $.y) is default($t) }
    is-deeply C.new.y, Any, 'attributes declared as a list';
    is $t, 5, 'the variable is untouched';
}

{
    my $t;
    BEGIN $t = 5;
    my class A { has $.x is default($t) }
    $t = 7;
    is A.new.x, 5, 'a value a BEGIN gave the variable counts';
    my constant T = 6;
    my class B { has Int $.x is default(T) }
    is B.new.x, 6, 'a constant';
    sub f { 4 }
    my class C { has $.x is default(f()) }
    is C.new.x, 4, 'a routine declared before';
}

{
    my Int $t = 5;
    my class A { has Int $.x is rw is default($t) }
    is-deeply A.new.x, Int, 'a typed scalar gives its type object';
    my $a = A.new(x => 3);
    $a.x = Nil;
    is-deeply $a.x, Int, 'and Nil restores it';
}

{
    my $n = 0;
    for ^3 { my class A { has $.x is default($n++) }; A.new }
    is $n, 0, 'the argument does not run at run time';
    my class A { has $.x is default({ $n++ }) }
    is A.new.x.(), 0, 'a closure is the value itself';
    is $n, 1, 'and closes over the variable';
}

{
    my class E { }
    my class A { has $.x is default(E.new) }
    ok A.new.x === A.new.x, 'every object shares the one value';
    my class B { has $.x is default(rand) }
    is B.new.x, B.new.x, 'which is computed once';
}

sub in-routine($t) { my class A { has $.x is default($t); method t { $t } }; A.new }
is-deeply in-routine(3).x, Any, 'a parameter has no value yet';
is in-routine(4).t, 4, 'and is untouched';

{
    class Own { my $t = 5; has $.x is default($t); has $.y = $t; method t { $t } }
    is-deeply Own.new.x, Any, "a variable of the class's own body";
    is Own.new.y, 5, 'keeps its value';
    is Own.t, 5, 'for the methods too';
}

throws-like 'my $t = 5; class A { has Int $.x is default($t) }',
    X::TypeCheck::Attribute::Default,
    'a value of the wrong type is refused',
    message => /'Can never assign default value Any (Any)' .* "'\$!x'" .* 'Int'/;

# A `BEGIN` in the initializer of an attribute.
sub begin-param($t) { my class A { has $.x = BEGIN { $t.defined }; method t { $t } }; A.new }
is-deeply begin-param(3).x, False, 'a BEGIN in an attribute reads a parameter';
is begin-param(3).t, 3, 'and does not write it';

{
    my $u;
    my class A { has $.x = BEGIN { $u = 9; 1 } }
    is $u, 9, 'what it writes is there before an object is made';
    is A.new.x, 1, 'and its value is the initializer';
}

{
    class OwnA { my $t; has $.x = BEGIN { $t = 7; 1 }; method t { $t } }
    is OwnA.t, 7, "it writes a variable of the class's own body";
    class OwnB { my $t = 5; has $.x = BEGIN { $t.defined }; has $.y = $t }
    is OwnB.new.y, 5, 'and one with an initializer keeps that';
    class OwnC { my $t = 5; my $z = BEGIN { $t.defined }; method t { $t } }
    is OwnC.t, 5, 'also from another variable of the body';
    is-deeply OwnB.new.x, False, 'the BEGIN saw it before';
}
