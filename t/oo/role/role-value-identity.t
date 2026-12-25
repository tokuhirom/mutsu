use Test;

# Laws of RakuLaws about roles and what does them (#24026).

plan 38;

# What a `role { ... }` expression gave is the role.
{
    my $r = role { has $.cool = 1 };
    my $i = 5;
    $i does $r;
    ok $i ~~ $r, 'a value does the anonymous role mixed into it';
    ok $i.does($r), '.does says so too';
    ok $i.^does($r), '.^does says so too';
    nok 'a' ~~ $r, 'another value does not';
    my $other = role { };
    nok $i ~~ $other, 'nor does the value do another anonymous role';
    my $h = { a => 1 };
    $h does $r;
    ok $h ~~ $r, 'a hash does it';
    my $named = role Named { };
    ok (5 but Named) ~~ $named, 'the same for a named role held in a variable';
    is (do given 5 but $r { when $r { 'yes' }; default { 'no' } }), 'yes', 'when asks the same';
}

# An only method of a role takes the call, whatever its arguments.
{
    my role A { method hi(Int $f) { 42 } }
    my $v = 0 but A;
    is $v.hi(1), 42, 'an only method of a mixed-in role is called';
    throws-like { $v.hi('x') }, X::TypeCheck::Binding::Parameter, 'an argument of the wrong type fails to bind';
    throws-like { $v.hi }, X::AdHoc, message => /'Too few positionals'/, 'a missing one too';
    my role M { multi method hi(Int $f) { 42 } }
    throws-like { (0 but M).hi('x') }, X::Multi::NoMatch, 'a multi has no match';
    my role T[::X] { method hi(X $f) { 42 } }
    my $c = 0;
    $c does T[Int];
    is $c.hi(3), 42, 'a type parameter takes its type';
    throws-like { $c.hi('x') }, X::TypeCheck::Binding::Parameter, 'and refuses another';
}

# Arguments that print alike are not the same argument.
{
    my role H[$v] { method v { $v } }
    is-deeply H[2].new.v, 2, 'an Int';
    is-deeply H['2'].new.v, '2', 'the string of the same digits';
    is-deeply H[2.0].new.v, 2.0, 'a Rat';
    is-deeply H[2e0].new.v, 2e0, 'a Num';
    is-deeply H['Int'].v, 'Int', 'the name of a type';
    is-deeply H[Int].v, Int, 'the type';
    my class A is H[2] { }
    my class B is H['2'] { }
    is-deeply (A.v, B.v), (2, '2'), 'as parents';
    is H['2'].new.^name, H['x'].new.^name, 'the name of the class says only the type';
}

# A role in a loop closes over each round's variables, also through a role.
{
    my @got;
    for 1 .. 2 -> $x {
        my role T { method foo { $x } }
        my role L does T { }
        my class D is L { }
        my class E does L { }
        @got.push: (D.new.foo, E.new.foo, L.new.foo);
    }
    is-deeply @got, [(1, 1, 1), (2, 2, 2)], 'a method that came through another role';
}

# A curried role does what the declaration for its arguments does.
{
    my role In1[::T] { }
    my role In3 { }
    my role U { }
    my role U[::T] does In1[T] { }
    my role U[::T, ::V] does In1[T] does In3 { }
    nok U[Int] ~~ In3, 'one argument';
    ok U[Int, Str] ~~ In3, 'two';
    ok U[Int] ~~ In1[Int], 'with its argument handed on';
    my class C1 { }
    my class C2 is C1 { }
    my $p = (C2, C1);
    my ($c, $d) = $p.list;
    ok U[C2, C2] ~~ U[$c, $d], 'arguments held in variables';
    nok U[C1, C1] ~~ U[$c, $d], 'must match one by one';
}

# are
{
    my role Doing { }
    my class Doer does Doing { }
    my class Doer2 does Doing { }
    ok (Doer, Doer2).are === Doing, '.are of type objects finds the role they share';
    ok (Doer.new, Doer2.new).are === Doing, 'as it does for objects';
    is (1,).are(Str).exception.message, "Expected 'Str' but got 'Int' in element 0", 'a list of one names the element';
    is Int.are(Str).exception.message, "Expected 'Str' but got 'Int'", 'a type object has none';
}

# Metaobjects
{
    ok (a => 1).HOW === Pair.HOW, 'a Pair has the metaobject of its type';
    ok (1 .. 2).HOW === Range.HOW, 'a Range too';
    is True.HOW.^name.subst('Perl6::'), Bool.HOW.^name.subst('Perl6::'), 'a Bool too';
    my $new := Metamodel::ClassHOW.new_type(name => 'Made');
    $new.^add_attribute(Attribute.new(name => '$!p', type => Int, package => $new, :has_accessor));
    $new.^compose;
    ok $new.new.p === Int, 'an attribute added at run time starts as its type';
    is $new.new(p => 5).p, 5, 'and takes a value';
    ok Failure ~~ Failure.^mro[1], 'a Failure is a Nil, also when Nil comes out of a list';
}
