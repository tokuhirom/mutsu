use Test;

# What a coercion type does with a value that is not simply converted: an
# undefined one, a Failure, one that the container rather than the element
# takes (#25105).

plan 6;

subtest 'an undefined value is converted by the method of the target' => {
    plan 8;
    sub as-num(Num() $x) { $x }
    sub version(Version() $x) { $x }
    quietly {
        is-deeply as-num(Nil), 0e0, 'Nil as Num()';
        is-deeply version(Nil), Version.new, 'Nil as Version()';
        is-deeply version(Int), Version.new, 'Int as Version()';
        my Rat() $r = 1; $r = Nil;
        is-deeply $r, Rat, "assigning Nil restores the default";
    }
    throws-like { as-num(Any) }, X::Method::NotFound, 'Any has no Num';
    throws-like { version(Str) }, X::Parameter::InvalidConcreteness, 'Str.Version wants an instance';
    throws-like { my Int() $x = Str }, Exception, message => /'Cannot create an Int from a \'Str\' type object'/,
        'a type object of Str makes no Int';
    throws-like { my Int() @a = Str }, Exception, message => /'Cannot create an Int from a \'Str\' type object'/,
        'nor as an element';
}

subtest 'a Failure' => {
    plan 9;
    sub f(Int() $x) { $x }
    multi m(Int() $x) { $x }
    throws-like { f(Failure.new("boom")) }, X::AdHoc, message => 'boom', 'an unhandled one is thrown';
    throws-like { m(Failure.new("boom")) }, X::AdHoc, message => 'boom', '... by a multi too';
    throws-like { my Int() $x = Failure.new("boom") }, X::AdHoc, message => 'boom', '... by an initializer';
    throws-like { my Int() $x; $x = Failure.new("boom") }, X::AdHoc, message => 'boom', '... by an assignment';
    is-deeply do { sub b(Bool() $x) { $x }; b(Failure.new("boom")) }, False, 'its Bool is no use of it';
    my $handled = Failure.new("boom");
    $handled.so;
    is-deeply f($handled), Int, 'a handled one answers its Int';
    is-deeply m($handled), Int, '... in a multi';
    is do { my Num() $x = $handled; $x }, NaN, '... and its Num';
    my $plain = Failure.new("boom");
    multi other(Int $x) { 1 }
    multi other(Str() $x) { 2 }
    try other($plain);
    ok $plain.handled, 'the binding, not the choice of the candidate, throws it';
}

subtest 'a container of a coercion type converts its elements' => {
    plan 6;
    my Pair() @p = {a => 1};
    is-deeply @p[0], (a => 1), 'a hash gives its pairs to a Pair() array';
    my Hash() @h = {a => 1};
    is-deeply @h[0], ${a => 1}, 'and itself to a Hash() array';
    my Str() @s = bag(1, 1);
    is-deeply @s[0], "1\t2", 'a bag gives its pairs';
    my Array() @a = 1, 2;
    is @a.raku, 'Array[Array(Any)].new($[1], $[2])', 'each converted element is an item';
    throws-like { my Int() @i = {a => 1} }, X::Multi::NoMatch, 'a Pair is no Int';
    throws-like 'my Int(Str) %h = k => 2.7', X::TypeCheck, 'an element of neither type is refused';
}

subtest 'a coercion to a subset' => {
    plan 3;
    my subset Even of Int where * %% 2;
    my Even() $x = "4";
    is-deeply $x, 4, 'a value of the subset is taken';
    throws-like { my Even() $y = True }, X::Coerce::Impossible, 'one outside is impossible';
    sub f(--> Even()) { 3 }
    throws-like { f() }, X::Coerce::Impossible, 'as a return value too';
}

subtest 'what the compiler refuses' => {
    plan 5;
    throws-like 'class A { has Int:D(Str:D) $.x }', X::Syntax::Variable::MissingInitializer,
        'a definite attribute wants a value';
    throws-like 'sub f(Int() @x) { }; f("a")', X::TypeCheck::Argument, 'a Str is no Int() array';
    throws-like 'sub f(Int() %x) { }; f(1)', X::TypeCheck::Argument, 'an Int is no Int() hash';
    throws-like 'sub f(Str $x) { }; f(True)', X::TypeCheck::Binding::Parameter,
        'True is a name, so the call is checked at run time';
    throws-like 'sub f(Str $x, $y) { }; f(1, True)', X::TypeCheck::Binding::Parameter,
        '... the whole call is';
}

subtest 'the choice between coercing candidates' => {
    plan 6;
    multi a(Int() $x) { 0 }
    multi a(Int $x) { 1 }
    throws-like { a(1) }, X::Multi::Ambiguous, 'Int() and Int are as narrow for an Int';
    is a("1"), 0, 'a Str reaches Int()';
    multi b(Int(Str) $x) { 0 }
    multi b(Str(Int) $x) { 1 }
    throws-like { b(1) }, X::Multi::Ambiguous, 'each takes an Int';
    multi c(Str:D() $x) { 1 }
    multi c(Str:U $x) { 2 }
    is c(Str), 2, 'the smiley of the target counts';
    multi d($x) { 1 }
    multi d($x is copy, *%h) { 2 }
    throws-like { d(1) }, X::Multi::Ambiguous, '`is copy` breaks no tie';
    my class C {
        multi method COERCE(Int $x) { C.new }
        multi method COERCE(Str $x) { C.new }
    }
    throws-like { my C() $x = <7> }, X::Multi::Ambiguous, 'an allomorph fits two COERCEs';
}
