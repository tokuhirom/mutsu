use v6;
use Test;

plan 42;

# Issue #23327: binding an attributive parameter assigns to the attribute, so
# the value is coerced to the attribute's sigil and checked against its type.

sub assignment-refused(&code, $what) {
    throws-like &code, X::TypeCheck::Assignment, $what;
}
sub binding-refused(&code, $what) {
    throws-like &code, X::TypeCheck::Binding::Parameter, $what;
}

# --- a hash attribute -----------------------------------------------------
{
    class H {
        has %.h;
        submethod BUILD(:%!h) { }
        method set(%!h) { self }
    }
    is-deeply H.new(h => (a => 1)).h, {a => 1}, 'BUILD: a Pair makes a Hash';
    is-deeply H.new.set((a => 1)).h, {a => 1}, 'a method: a Pair makes a Hash';
    is-deeply H.new(h => {a => 1}).h, {a => 1}, 'BUILD: a Hash';
    is-deeply H.new(h => Map.new((a => 1))).h, {a => 1}, 'BUILD: a Map';
    is H.new(h => bag("a")).h.^name, 'Hash', 'BUILD: a Bag';
    is-deeply H.new.h, {}, 'BUILD: no argument';
    binding-refused { H.new(h => 5) }, 'BUILD: an Int';
    binding-refused { H.new.set(5) }, 'a method: an Int';

    class IntH {
        has Int %.h;
        submethod BUILD(:%!h) { }
        method set(%!h) { self }
    }
    is-deeply IntH.new(h => (a => Nil)).h<a>, Int, 'typed: a Nil value';
    is IntH.new(h => {a => 1}).h.^name, 'Hash[Int]', 'typed: the container keeps its type';
    assignment-refused { IntH.new(h => {a => "x"}) }, 'typed: BUILD checks the values';
    assignment-refused { IntH.new.set({a => "x"}) }, 'typed: a method checks the values';

    class DefH { has %.h is default(4); submethod BUILD(:%!h) { } }
    is-deeply DefH.new(h => (a => Nil)).h<a>, 4, 'a default: a Nil value';
    is-deeply DefH.new(h => {a => 1}).h<z>, 4, 'a default: a missing key';
    is-deeply DefH.new.h<z>, 4, 'a default: no argument';
}

# --- an array attribute ---------------------------------------------------
{
    class A {
        has @.a;
        submethod BUILD(:@!a) { }
        method set(@!a) { self }
    }
    is-deeply A.new(a => (1, 2)).a, [1, 2], 'BUILD: a List makes an Array';
    is-deeply A.new(a => (1, Nil)).a[1], Any, 'BUILD: a Nil element';
    is-deeply A.new.set((1, Nil)).a[1], Any, 'a method: a Nil element';
    is-deeply A.new(a => 1..3).a, [1, 2, 3], 'BUILD: a Range';
    binding-refused { A.new(a => 5) }, 'BUILD: an Int';

    class IntA {
        has Int @.a;
        submethod BUILD(:@!a) { }
        method set(@!a) { self }
        method slurp(*@!a) { self }
    }
    is-deeply IntA.new(a => (1, Nil)).a[1], Int, 'typed: a Nil element';
    is IntA.new(a => (1, 2)).a.^name, 'Array[Int]', 'typed: the container keeps its type';
    assignment-refused { IntA.new(a => (1, "x")) }, 'typed: BUILD checks the elements';
    assignment-refused { IntA.new.set((1, "x")) }, 'typed: a method checks the elements';
    assignment-refused { IntA.new.slurp(1, "x") }, 'typed: a slurpy checks the elements';
    is-deeply IntA.new.slurp(1, 2).a.List, (1, 2), 'typed: a slurpy';

    class DefA { has @.a is default(4); submethod BUILD(:@!a) { } }
    is-deeply DefA.new(a => (1, Nil)).a[1], 4, 'a default: a Nil element';
    is-deeply DefA.new(a => [1]).a[3], 4, 'a default: a missing element';
    is-deeply DefA.new.a[3], 4, 'a default: no argument';
}

# --- a scalar attribute ---------------------------------------------------
{
    class S {
        has Int $.s;
        submethod BUILD(:$!s) { }
        method set($!s) { self }
        method maybe($!s?) { self }
    }
    is S.new(s => 5).s, 5, 'BUILD: a value of the type';
    is-deeply S.new(s => Nil).s, Int, 'BUILD: Nil';
    assignment-refused { S.new }, 'BUILD: an omitted argument is Any';
    assignment-refused { S.new(s => "x") }, 'BUILD: another type';
    assignment-refused { S.new(s => 1).set("x") }, 'a method: another type';
    is S.new(s => 1).set(6).s, 6, 'a method: a value of the type';

    assignment-refused { S.new(s => 1).maybe }, 'a method: an omitted argument';

    class TypedParam { has Int $.s; submethod BUILD(Int :$!s) { } }
    is-deeply TypedParam.new.s, Int, 'an omitted typed parameter is its type object';
    class Default { has Int $.s; submethod BUILD(:$!s = 4) { } }
    is Default.new.s, 4, 'the default of the parameter';
    class Computed { has Int $.s; submethod BUILD(:$x, :$!s = $x) { } }
    is Computed.new(x => 5).s, 5, 'a computed default';
    assignment-refused { Computed.new(x => "x") }, 'a computed default of another type';
    class Untyped { has $.s; submethod BUILD(:$!s) { } }
    is-deeply Untyped.new.s, Any, 'an untyped attribute';

    class Child is S { }
    assignment-refused { Child.new(s => "x") }, 'a parent class with the BUILD';
}
