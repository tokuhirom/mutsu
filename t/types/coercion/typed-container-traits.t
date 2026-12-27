use Test;

# The type of an `@` or `%` declaration parameterizes the container class its
# `is` trait names.

plan 43;

class M is Hash { method size { self.elems } }
class L is Array { }

{
    my %h{Int} is Hash[Int];
    %h{1} = "a";
    is %h{1}, "a", 'the value type of `my %h{Int} is Hash[Int]` is Any';
    is %h.keys.raku, '(1,).Seq', '... and its keys are Int';
    is-deeply (%h.of, %h.keyof), (Any, Int), '... which .of and .keyof answer';
    is %h.^name, 'Hash[Int][Any,Int]', '... and .^name shows both types';
    ok %h ~~ Hash[Int], '... and it is a Hash[Int]';
}
{
    my Str @a is Array[Int];
    @a[0] = "x";
    is-deeply (@a[0], @a.of), ("x", Str), 'the declared type of the array counts';
    throws-like { @a[0] = 3 }, X::TypeCheck::Assignment, '... and refuses others';
    ok @a ~~ Array[Int], '... of a child of Array[Int]';
}
{
    my %h{Int} is M;
    %h{1} = 2;
    is %h.^name, 'M[Any,Int]', 'a Hash subclass takes the key type';
    is %h.keys.raku, '(1,).Seq', '... and keeps Int keys';
    is %h.size, 1, '... and has its methods';
    throws-like { %h<a> = 4 }, X::TypeCheck::Binding::Parameter, '... and refuses a Str key';
    is %h.elems, 1, '... which stores nothing';
}
{
    my %h{Int} is M = (1 => 2, 3 => 4);
    is %h{3}, 4, 'the initializer of such a hash keeps Int keys';
    %h = 5 => 6;
    is %h{5}, 6, '... and so does an assignment';
    my Str %g{Int} is M;
    %g{2} = "a";
    throws-like { %g{3} = 4 }, X::TypeCheck::Assignment, 'both types of `my Str %g{Int} is M` count';
}
{
    my Str %h is SetHash;
    %h<a>++;
    is %h.raku, 'SetHash[Str].new("a")', '`my Str %h is SetHash` is a SetHash[Str]';
    throws-like { %h{3}++ }, X::TypeCheck::Binding, '... which refuses an Int element';
    %h = <x y>;
    is %h.keys.sort, 'x y', '... and can be assigned';
    throws-like { %h = 1, 2 }, X::TypeCheck::Binding, '... elements of its type only';
}
{
    my Str %h is BagHash;
    %h<a> += 3;
    is %h<a>, 3, '`my Str %h is BagHash` counts';
    is-deeply (%h.of, %h.keyof), (UInt, Str), '... with Str elements';
    my Str %m is MixHash = a => 1.5;
    is %m.^name, 'MixHash[Str]', 'a typed MixHash';
    is %m<a>, 1.5, '... has its weights';
    my Int %s is Set = 1, 2;
    is %s.^name, 'Set[Int]', 'a typed Set';
    ok %s{2}, '... has its elements';
    throws-like { my Str %b is SetHash = 1, 2 }, X::TypeCheck::Binding, 'an initializer is checked';
}

throws-like 'my %h{Int} is Map', X::AdHoc, message => /parameterize/, 'a Map takes no key type';
throws-like 'my Int %h is Map', X::AdHoc, message => /parameterize/, '... and no value type';
throws-like 'my %h{Int} is SetHash', X::AdHoc, 'a SetHash takes no key type';
throws-like 'my class C { }; my Int %h is C', Exception, message => /parameterize/, 'nor does a plain class';

{
    class A {
        has Str %.set is SetHash;
        has Int @.list is L;
        has %.keyed{Int} is M;
        has Str @.strs is Array[Int];
        method add($x) { %!set{$x}++ }
    }
    my $a = A.new(set => <a b>, list => (1, 2), keyed => (1 => 2, 3 => 4));
    is $a.set.^name, 'SetHash[Str]', 'a typed attribute that is a SetHash';
    is $a.set.keys.sort, 'a b', '... takes its elements from .new';
    $a.add("c");
    ok $a.set<c>, '... and from a method';
    throws-like { $a.add(3) }, X::TypeCheck::Binding, '... which checks them';
    throws-like { A.new(set => (1, 2)) }, X::TypeCheck::Binding, '... as .new does';
    is $a.list.^name, 'L[Int]', 'a typed attribute that is an Array subclass';
    throws-like { $a.list[0] = "x" }, X::TypeCheck::Assignment, '... checks an element store';
    is $a.list, '1 2', '... which stores nothing';
    is $a.keyed.^name, 'M[Any,Int]', 'an attribute with a key type';
    is $a.keyed{3}, 4, '... keeps Int keys';
    is $a.strs.of, Str, 'the declared type of an `is Array[Int]` attribute counts';
}
{
    role R { has Str %.h is SetHash }
    class B does R { }
    is B.new(h => <a>).h.^name, 'SetHash[Str]', 'an attribute from a role';
}
