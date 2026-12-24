use Test;

# An adverb on a slice of a shaped hash works on the entries the slice names.

plan 15;

{
    my %h{Str;Int};
    %h{"a";1} = 5;
    %h{"b";1} = 7;
    %h{"b";2} = 8;

    is-deeply %h{"a", "zz";1}:exists, (True, False), ':exists';
    is-deeply %h{"a", "zz";1}:!exists, (False, True), ':!exists';
    is %h{*;1}:exists, (True, True), ':exists with a *';

    is-deeply %h{"a", "zz", "b";1}:kv, ($("a", 1), 5, $("b", 1), 7), ':kv leaves out what is not there';
    is-deeply %h{"a", "zz";1}:!kv, ($("a", 1), 5, $("zz", 1), Any), ':!kv does not';
    is-deeply %h{"a", "zz";1}:p, (("a", 1) => 5,), ':p';
    is (%h{"a", "zz";1}:!p).elems, 2, ':!p';
    is-deeply %h{"a", "b";1}:k, ($("a", 1), $("b", 1)), ':k';
    is-deeply %h{"b";1, 2, 3}:v, (7, 8), ':v';
    is (%h{*;*}:kv).elems, 6, ':kv with a * in every dimension';
    is-deeply %h{"b";1..2}:v, (7, 8), 'a Range as a dimension';

    is-deeply %h{"a", "zz";1}:delete, (5, Any), ':delete gives the values';
    is %h.elems, 2, '... and removes the entries';
    is (%h{*;1}:delete), (7,), ':delete with a *';
    is-deeply %h.values.List, (8,), '... leaves the others';
}
