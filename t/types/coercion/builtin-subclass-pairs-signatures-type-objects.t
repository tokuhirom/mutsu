use Test;

# Classes that inherit from `Pair`, `Signature`, `Enumeration` and the number
# types.

plan 25;

{
    my class A is Pair { method Str { 'S' } }
    is A.new('k', 3) cmp A.new('k', 4), Less, 'pairs of a class with its own Str compare as pairs';
    is A.new('k', 3) cmp (k => 3), Same, '... with a plain pair too';
    is A.new('k', 3).Stringy, 'S', '.Stringy asks the Str of the class';
    is ~A.new('k', 3), 'S', '... as prefix ~ does';
    my class Z is Pair { method Stringy { 'Z' } }
    is Z.new('k', 3).Stringy, 'Z', 'a Stringy of its own';

    my class P is Pair {
        method gist { 'g' ~ callsame }
        method raku { 'r' ~ callsame }
        method Str  { 's' ~ callsame }
    }
    is P.new('k', 3).gist, 'gk => 3', 'callsame from gist';
    is P.new('k', 3).raku, 'r:k(3)', '... from raku';
    is P.new('k', 3).Str, "sk\t3", '... from Str';
}

{
    my class S is Signature { }
    is S.new.params.elems, 0, 'an empty signature has no parameters';
    is S.new.arity, 0, '.arity';
    is S.new.count, 0, '.count';
    is-deeply S.new(:params(), :returns(Int)).returns, Int, '.returns';
    is S.new.^name, 'S', 'an object of the class';
}

{
    my class E is Enumeration { }
    throws-like { E.new }, X::Constructor::BadType, 'a class that is Enumeration makes no objects';
    throws-like { Enumeration.new }, X::Constructor::BadType, 'nor does Enumeration';
}

{
    my class I is Int { }
    my class N is Num { }
    my class R is Rat { }
    for I, N, R -> $type {
        my $name = $type.^name;
        throws-like { $type + 1 }, X::Numeric::Uninitialized, "$name + 1";
        throws-like { 2 * $type }, X::Numeric::Uninitialized, "2 * $name";
        throws-like { $type == 1 }, X::Numeric::Uninitialized, "$name == 1";
    }
}

is-deeply Nil.is-lazy, False, 'Nil is not lazy';
