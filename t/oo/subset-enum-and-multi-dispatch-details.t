use Test;

plan 8;

subtest 'a subset of T:D is narrower than T', {
    my subset S of Int:D where 1..5;
    multi f(Int $x) { "I" }
    multi f(S $x) { "S" }
    is f(9), "I", 'outside the subset';
    is f(2), "S", 'the subset';
    my class A {
        multi method f(Int $x) { "I" }
        multi method f(S $x) { "S" }
    }
    is A.f(3), "S", 'a method';
}

subtest 'a computed enum list in an EVAL', {
    is EVAL('my enum E (<a b> Z=> (1, 2)); b.value'), 2, 'Z=>';
    is EVAL('my enum E (<a b> X=> 3); b.value'), 3, 'X=>';
}

subtest 'a junction as a constraint takes a value with a mixed-in Str', {
    my subset T of Int where 3|4;
    ok (4 but "x") ~~ T, 'a subset';
    nok (5 but "x") ~~ T, 'another value';
    multi f(Int $x where 3|4) { 1 }
    multi f($) { 2 }
    is f(4 but "x"), 1, 'a where clause of a multi';
}

subtest 'an exception in the where clause of a multi', {
    multi f($x where * > 3) { 1 }
    multi f($x) { 2 }
    is f("abc"), 2, 'a Failure is false';
    is f(2), 2, 'false goes to the next candidate';
    multi g($x where *.nosuch) { 1 }
    multi g($x) { 2 }
    throws-like { g("abc") }, X::Method::NotFound, 'a missing method';
    multi h(Int $x where { die "boo" }) { 1 }
    multi h(Int $x) { 2 }
    throws-like { h(3) }, X::AdHoc, message => 'boo', 'die';
}

subtest 'slurpies and captures are equally narrow', {
    multi f(|c) { 1 }
    multi f(+@x) { 2 }
    throws-like { f(1) }, X::Multi::Ambiguous, '|c and +@x';
    multi h($x) { 1 }
    multi h(+@x) { 2 }
    is h(1), 1, 'a positional is narrower';
}

subtest 'candidates that lack only a writable argument', {
    multi f("a") { 1 }
    multi f($x is rw) { 2 }
    throws-like { f(True) }, X::Multi::NoMatch,
        message => /'the following candidates' \s+ 'match the type but require mutable arguments:'/,
        'are listed apart';
}

subtest 'coercion into a subset', {
    my subset U of Int where * > 2;
    throws-like { U(True) }, X::Coerce::Impossible,
        message => /'method Int returned an instance of Int'/, 'the method of the base type is called';
    is U(True + 4), 5, 'a value that fits';
    my subset V where * > 2;
    throws-like { V(1) }, X::Coerce::Impossible,
        message => /'no acceptable coercion method found'/, 'a subset of Any';
}

subtest 'a literal that no parameter takes is a compile-time error', {
    for 'enum E (a => "x"); sub f(E $x) { }; f(1)',
        'class C { }; sub f(C $x) { }; f(1)',
        'role R { }; sub f(R $x) { }; f("a")',
        'multi f(Int $x is rw) { }; multi f(Str $y is rw) { }; f(1)' {
        throws-like $_, X::TypeCheck::Argument, $_;
    }
    lives-ok { EVAL 'class D { }; sub f(D $x) { }; f(D.new); f(D)' }, 'an object of the class';
}
