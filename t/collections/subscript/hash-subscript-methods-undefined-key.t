use v6;
use Test;

# The subscript methods turn an undefined key into the text a subscript does.
plan 9;

quietly {
    my %h = '' => 1, '(Any)' => 2;
    is %h.AT-KEY(Any), 1, 'AT-KEY';
    ok %h.EXISTS-KEY(Str), 'EXISTS-KEY';
    %h.ASSIGN-KEY(Any, 5);
    is %h{''}, 5, 'ASSIGN-KEY';
    is %h{'(Any)'}, 2, 'ASSIGN-KEY leaves the other entry';
    my $bound = 7;
    %h.BIND-KEY(Any, $bound);
    is %h{''}, 7, 'BIND-KEY';
    is %h.DELETE-KEY(Any), 7, 'DELETE-KEY';
    is-deeply %h.keys.sort.List, ('(Any)',), 'DELETE-KEY leaves the other entry';

    my %o{Any} = (Any) => 3;
    is %o.AT-KEY(Any), 3, 'an object hash keeps the key itself';
    nok %o.EXISTS-KEY(''), 'and has no empty text';
}
