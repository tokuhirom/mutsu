use Test;

# A `my method` of a role is called as a function from the role's own methods;
# a routine of that name elsewhere is another one.

plan 21;

sub m($) { 'outer' }

{
    role Plain { my method m() { 3 }; method t { m(self) }; method amp { &m(self) } }
    class PlainC does Plain { }
    is PlainC.new.t, 3, 'called from a method of the role';
    is PlainC.new.amp, 3, 'and through its code object';
    is Plain.new.t, 3, 'also in a punned role';
    is (5 but Plain).t, 3, 'and in a mixin';
    is m(1), 'outer', 'the outer routine of the name is another one';
}

{
    role Before { method t { m(self) }; my method m() { 4 } }
    class BeforeC does Before { }
    is BeforeC.new.t, 4, 'declared after the method that calls it';
}

{
    role Typed[::T] { my method m() { T }; method t { m(self) } }
    class TypedI does Typed[Int] { }
    class TypedS does Typed[Str] { }
    is TypedI.new.t.^name, 'Int', 'the type argument of the composition';
    is TypedS.new.t.^name, 'Str', 'and of another one';
}

{
    role One { my method m() { 1 }; method one { m(self) } }
    role Two { my method m() { 2 }; method two { m(self) } }
    class Both does One does Two { }
    is Both.new.one, 1, 'two roles of one class each have their own';
    is Both.new.two, 2, 'also the second';
    class OnlyTwo does Two { method own { m(self) } }
    is OnlyTwo.new.two, 2, 'also when a class does only one of them';
    is OnlyTwo.new.own, 'outer', 'a method of the class sees the outer routine';
}

{
    role Attr { has $.a = 5; my method m() { $!a }; method t { m(self) } }
    class AttrC does Attr { }
    is AttrC.new(a => 6).t, 6, 'reads an attribute';
    role Args { my method m($x, :$y) { "$x$y" }; method t { m(self, 1, y => 2) } }
    class ArgsC does Args { }
    is ArgsC.new.t, '12', 'takes arguments';
    role Built { my method m() { 8 }; has $.x = m(1); has $.y; submethod TWEAK { $!y = m(self) } }
    class BuiltC does Built { }
    is BuiltC.new.x, 8, 'called from an attribute default';
    is BuiltC.new.y, 8, 'and from TWEAK';
    role Nested { my method m() { 9 }; method t { (1, 2).map({ m(self) }).join } }
    class NestedC does Nested { }
    is NestedC.new.t, '99', 'called from a block of a method';
}

{
    role Sub { my $n = 1; my sub m($) { $n++ }; method t { m(self) } }
    class SubC does Sub { }
    is SubC.new.t, 1, 'a `my sub` of the role with the name of an outer sub';
    is SubC.new.t, 2, 'keeps its own variable';
    is m(1), 'outer', 'and leaves the outer one alone';
    throws-like { SubC.new.m }, X::Method::NotFound, 'it is not a method';
}
