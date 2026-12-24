use Test;

# The target of a coercion type is the type its declaration sees. A caller's
# `my class` of the same name changes nothing (#23595).

plan 18;

sub to-bool(Bool(Mu) $x) { $x.raku }
sub to-int(Int() $x) { $x.raku }
sub to-str(Str() $x) { $x.raku }
sub returns-int(Any $x --> Int()) { $x }
sub local-int { my Int() $x = "4"; $x.raku }
multi m(Int() $x) { "one $x" }
multi m(Int() $x, $y) { "two $x" }
class C {
    has Int() $.i;
    method m(Int() $x) { $x.raku }
}
my &pointy = -> Int() $x { $x.raku };
my &anon = sub (Int() $x) { $x.raku };
subset Positive of Int where * > 0;
sub positive(Positive() $x) { $x.raku }

{
    my class Bool { }
    is to-bool(1), 'Bool::True', 'a sub: Bool(Mu)';
    # `ok` itself takes a `Bool(Mu)`
    ok 1, 'a module: ok';
}
{
    my class Int { }
    my class Str { }
    my class Positive { }
    is to-int("3"), '3', 'a sub: Int()';
    is to-str(1), '"1"', 'a sub: Str()';
    is returns-int("5").raku, '5', 'a return type';
    is local-int, '4', 'a variable';
    is m("3"), 'one 3', 'a multi';
    is C.m("3"), '3', 'a method';
    is C.new(i => "3").i.raku, '3', 'an attribute';
    is pointy("3"), '3', 'a pointy block';
    is anon("3"), '3', 'an anonymous sub';
    is positive("3"), '3', 'a subset';
}

# Classes of the program
class Foo {
    method v { 'outer' }
    method COERCE($) { self.new }
}
sub to-foo(Foo() $x) { $x.v }
is to-foo(1), 'outer', 'a class';
{
    my class Foo {
        method v { 'inner' }
        method COERCE($) { self.new }
    }
    is to-foo(1), 'outer', 'a class, called where another one hides it';
    sub inner(Foo() $x) { $x.v }
    is inner(1), 'inner', 'the inner class, where it is declared';
}

# A lexical class that takes a core type's name
{
    my class Date {
        has $.from;
        method COERCE($from) { self.new(:$from) }
    }
    sub to-date(Date() $x) { $x.from }
    is to-date(7), 7, 'a my class named like a core type';
    sub from-int(Date(Int) $x) { $x.from }
    is &from-int.signature.raku, ':(Date(Int) $x)', 'its name in a signature';
    try from-int("x");
    nok $!.message.contains("\0"), 'its name in an error';
}
