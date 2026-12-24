use Test;

# The type of an attribute is the class visible where it is declared, a
# `my class` that shadows an outer one included (#23427).
plan 6;

class Inner { has $.outer }
my $outer-instance = Inner.new;

{
    my class Inner { has $.val }
    my class Holder {
        has Inner $.one;
        has Inner @.many;
        has Inner %.named;
        method add($v) { @!many.push: Inner.new(val => $v); @!many.elems }
    }
    is Holder.new(one => Inner.new(val => 3)).one.val, 3, 'a scalar attribute';
    is Holder.new(many => (Inner.new(val => 4),)).many[0].val, 4, 'an array attribute';
    is Holder.new(named => { a => Inner.new(val => 5) }).named<a>.val, 5, 'a hash attribute';
    is Holder.new.add(6), 1, 'a push from a method';
    dies-ok { Holder.new(many => ($outer-instance,)) }, 'the outer class is refused';
}

{
    my class Other { has $.val }
    my class Holder { has Other @.many }
    is Holder.new(many => (Other.new(val => 1),)).many.elems, 1, 'a lexical class that shadows nothing';
}
