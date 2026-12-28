use Test;

# A loop's label is a term in the scope the loop stands in, from the loop on.
# Elsewhere the word is that of an undeclared routine (#25158).

plan 9;

for 'say K; K: for 1 { }'            => 'ahead of the loop',
    '{ K: for 1 { } }; say K'        => 'behind the block that holds the loop',
    'sub f { K }; K: for 1 { f() }'  => 'in a sub ahead of the loop' -> (:key($code), :value($where)) {
    throws-like { EVAL $code }, X::Undeclared::Symbols, "the word of a label $where";
}

L: for 1 {
    is L.name, 'L', 'in the loop it is the label';
    my sub name { L.name }
    is name(), 'L', 'in a sub in the loop as well';
}
is L.^name, 'Label', 'and behind the loop';

is EVAL('{ M: for 1 { } }; sub M { 5 }; M'), 5, 'a sub of the name is called';
is EVAL('{ M: for 1 { } }; my \M = 4; M'), 4, 'a term of the name is read';
is EVAL('{ M: for 1 { } }; class M { }; M.^name'), 'M', 'a class of the name is meant';
