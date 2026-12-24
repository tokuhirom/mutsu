use Test;
use lib 't/lib';

# The package of a class declared under a core type's name holds its nested
# types and its `our` variables as any other class's does (#23539).

plan 21;

class Order {
    class Item { has $.n }
    enum Kind <retail bulk>;
    our $count = 5;
    our @log = 1, 2;
    has Item @.items;
    method add($n) { @!items.push(Item.new(:$n)); self }
    method count() { $count }
}
is Order::Item.new(:n(1)).n, 1, 'a class nested in one named like a core enum';
is Order::Item.^name, 'Order::Item', '... has its full name';
is Order::bulk, 'bulk', 'an enum value nested in it';
is Order.new.add(3).items[0].n, 3, 'a nested class types an attribute';
is $Order::count, 5, 'an our variable read from outside';
is-deeply @Order::log, [1, 2], 'an our array read from outside';
$Order::count = 6;
is Order.count, 6, 'the class sees a store from outside';

class Range {
    my class Item { has $.n }
    our $seen = 7;
    has Item @.items;
    has Item $.last;
    method add($n) { @!items.push($!last = Item.new(:$n)); self }
}
my $range = Range.new.add(4);
is $range.items[0].n, 4, 'a lexical class of it types an array attribute';
is $range.last.n, 4, '... and a scalar one';
is $Range::seen, 7, 'its our variable';

{
    my class Seq { class Item { }; our $seen = 8 }
    is Seq::Item.new.^name, 'Seq::Item', 'a class nested in a lexical one';
    is $Seq::seen, 8, 'its our variable';
}
{
    my enum Colour <red green>;
    {
        my class Colour { class Item { } }
        is Colour::Item.^name, 'Colour::Item', 'a lexical class hides an outer enum of its name';
    }
    is Colour::green, 'green', '... which keeps its values';
}
{
    # A routine names the types its class declares.
    my class Holder {
        class Item { }
        my class Inner { }
        enum Kind <one two>;
        subset Positive of Int where * > 0;
        method typed() {
            my Item $scalar = Item.new;
            my Item @array = $scalar;
            my Inner $inner .= new;
            my Kind $kind = two;
            my Positive $n = 3;
            "{ $scalar.^name } { @array.elems } { $inner.^name } $kind $n"
        }
        method refuses() { my Item $x = 5 }
    }
    is Holder.typed, 'Holder::Item 1 Holder::Inner two 3', 'variables of the types a lexical class declares';
    dies-ok { Holder.refuses }, '... refuse other values';
    is Holder::two, 'two', 'an enum value of a lexical class';
}
{
    my class Order { class Item { }; method typed() { my Item $x = Item.new; $x.^name } }
    is Order.typed, 'Order::Item', 'the same in one named like a core type';
}
sub core-pair(Pair $r) { $r.key }
class Pair {
    subset Positive of Int where * > 0;
    role Mark { }
    class Marked does Mark { }
    method positive(Positive $x) { $x }
    method marked(Mark $x) { $x.^name }
}
is core-pair(1 => 2), 1, 'a parameter written before the class has the core type';
is Pair.positive(3), 3, 'a subset of the class types a parameter';
is Pair.marked(Pair::Marked.new), 'Pair::Marked', 'and so does a role of it';
