use v6;
use Test;

# Every subscript of a hash with a coercion key type names the entry of the
# converted key.

plan 17;

{
    my %h{Str()};
    %h{1} = 2;
    is %h{1}, 2, 'a read converts the key';
    ok %h{1}:exists, 'so does :exists';
    is %h{1}:delete, 2, 'and :delete';
    is %h.elems, 0, 'which removes the entry';
}
{
    my %h{Str()};
    my @keys = 1, 2;
    %h{@keys} = 5, 6;
    is-deeply %h.keys.sort.List, ('1', '2'), 'a slice store converts each key';
    is-deeply %h{@keys}.List, (5, 6), 'a slice read finds them';
    is-deeply (%h{1, 2}:delete).List, (5, 6), 'a slice :delete, too';
}
{
    my %h{Int()};
    %h{"3"}++;
    %h{"3"}++;
    is %h{3}, 2, 'an increment converts the key';
    is-deeply (%h{"3"}:p), ("3" => 2), ':p finds the entry and answers the written key';
    is-deeply (%h{"3", "4"}:k), ("3",), 'and so does :k with a slice';
    %h{"4"}<a> = 1;
    is %h{4}<a>, 1, 'a nested store converts the outer key';
    is %h{"4"}<a>, 1, 'as does a nested read';
}
{
    my %h{Int()};
    %h{4} = 6;
    my $bound := %h{"4"};
    $bound = 9;
    is %h.elems, 1, 'a binding creates no second entry';
    is %h{4}, 9, 'and is the element';
    %h{5} = [1, 2];
    %h{"5"}[0]:delete;
    is %h{5}.elems, 2, 'a :delete below a converted key';
    nok %h{5}[0].defined, 'removes the element';
    dies-ok { %h{"x"} = 1 }, 'a key that cannot be converted is refused';
}
