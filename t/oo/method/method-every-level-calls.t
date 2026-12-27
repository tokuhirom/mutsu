use Test;

# `.*`, `.+` and `.?`, qualified calls, and a `.wrap` around a multi method's
# dispatcher.

{
    class A {
        multi method m(Int $a, $b) { 'int-any' }
        multi method m($a, Int $b) { 'any-int' }
        multi method one(Int $a) { 'A' }
        multi method kind(A:D: $x) { 'object' }
        multi method kind(A:U: $x) { 'type' }
    }
    class B is A {
        proto method one(|) {*}
        multi method one(Str $a) { 'B' }
    }
    throws-like { A.new.*m(1, 2) }, X::Multi::Ambiguous, '.* on an ambiguous call';
    throws-like { A.new.+m(1, 2) }, X::Multi::Ambiguous, '.+ on an ambiguous call';
    throws-like { A.*m(1, 2) }, X::Multi::Ambiguous, '.* on a type object';
    throws-like { B.new.*one(1) }, X::Multi::NoMatch, 'a proto of a class keeps the candidates of its parent out';
    is A.new.*kind(1), ('object',), 'the invocant chooses among the candidates';
    is A.*kind(1), ('type',), '... for a type object too';
}

{
    my @ran;
    class First { multi method m($a) { @ran.push: 'First'; 1 } }
    class Second is First { multi method m(Int $a) { @ran.push: 'Second'; 2 } }
    class Third is Second { proto method m(|) {*}; multi method m($a) { @ran.push: 'Third'; 3 } }
    is Third.new.*m('x'), (3, 1, 1), 'one answer for each class with a dispatcher';
    is @ran.join(' '), 'Third First First', '... the most derived first';
}

# The built-in methods of a parent answer after the user's.
{
    class Named { method gist { 'mine' }; method elems { 5 }; method zork { 7 } }
    my @gists = Named.new.*gist;
    is @gists.elems, 2, 'Mu.gist answers too';
    is @gists[0], 'mine', '... after the class';
    is Named.new.*elems, (5, 1), '.* reaches Any.elems';
    is Named.new.+elems, (5, 1), 'so does .+';
    is Named.*elems, (5, 1), '... and .* on a type object';
    is Named.new.*zork, (7,), 'a method no built-in class has';
}

# A qualified call names the class whose method runs.
{
    class Parent { method t { 'Parent' } }
    class Child is Parent { method t { 'Child' }; method s { 'Child s' } }
    class Stranger { method zz { 1 } }
    is Child.new.Parent::t, 'Parent', 'the method of the parent';
    throws-like { Child.new.Parent::s }, X::Method::InvalidQualifier,
        'the class of the object does not stand in for the qualifier';
    throws-like { Child.Parent::s }, X::Method::InvalidQualifier, '... nor does a type object';
    ok Child.new.?Parent::s =:= Nil, '.? answers Nil there';
    ok Child.new.?Stranger::zz =:= Nil, '... and for a class it does not inherit from';
    is Child.new.*Parent::s, (), '.* answers an empty list';
    is Child.new.Parent::gist.WHAT, Str, 'a built-in method the qualifier inherits';
}

# A wrapper around the dispatcher runs before any candidate is looked for.
{
    my @ran;
    class Outer { proto method m(|) {*}; multi method m(Int $a) { @ran.push: 'm'; 'm' } }
    Outer.^find_method('m').wrap: -> |c { @ran.push: 'wrap'; callsame };

    throws-like { Outer.new.m([]) }, X::Multi::NoMatch, 'no candidate';
    is @ran.join(' '), 'wrap', '... behind the wrapper';
    @ran = ();
    is Outer.new.*m(1), ('m',), '.* runs the wrapper';
    is @ran.join(' '), 'wrap m', '... then the method';
    @ran = ();
    throws-like { Outer.new.+m([]) }, X::Multi::NoMatch, '.+ without a candidate';
    is @ran.join(' '), 'wrap', '... runs the wrapper as well';
    @ran = ();
    is Outer.new.Outer::m(1), 'm', 'a qualified call';
    is @ran.join(' '), 'wrap m', '... runs it';
}

{
    class Answers { proto method m(|) {*}; multi method m(Int $a) { 1 } }
    Answers.^find_method('m').wrap: -> |c { 'wrapper' };
    is Answers.new.m('x'), 'wrapper', 'a wrapper may answer for a call nobody takes';
    is Answers.new.*m('x'), ('wrapper',), '... under .* too';
}

done-testing;
