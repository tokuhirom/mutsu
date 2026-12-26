use v6;
use Test;

# A set operator flattens the nested lists of a list operand, whatever the type
# of the other operand is; an Array keeps its elements whole.

plan 26;

for bag(9), mix(9) -> $other {
    my $type = $other.^name;
    is ((1, (2, 3)) (+) $other).elems, 4, "(+) beside a $type";
    is ($other (+) (1, (2, 3))).elems, 4, "... on the right";
    is ((1, (2, (3, 4))) (|) $other).elems, 5, "(|) beside a $type, two levels";
    is ((1, (2, 3)) (^) $other).elems, 4, "(^) beside a $type";
    is ((1, (9, 3)) (-) $other).elems, 2, "(-) beside a $type";
    is ([1, (2, 3)] (+) $other).elems, 3, "an Array beside a $type keeps its elements";
}
is ((1, (2, 3)) (.) bag(1, 2)).elems, 2, '(.) beside a Bag';
is ((1, (2, 3)) (&) mix(2)).elems, 1, '(&) beside a Mix';
is ((1, (1..3).map(* + 1)) (|) set(9)).elems, 5, 'a Seq is flattened as well';
is ([(+)] (1, (2, 3)), bag(9), (4, (5, 6))).elems, 7, 'a reduction';
is ((1, (2, 3)) (+) (9,)).elems, 3, '(+) of two lists counts their elements as they are';
is ((1, (2, 3)) (|) (9,)).elems, 4, '... (|) flattens them';
is ([(+)] (1, (2, 3)), (9,), (8, (7, 6))).elems, 6, '... and so does each further step of a reduction';

{
    my class M is Mix { }
    my $one = M.new-from-pairs: 1 => 2;
    isa-ok ([(+)] $one), M, 'a reduction with (+) over one Mix subclass';
    isa-ok ([(|)] $one), M, '... with (|)';
    isa-ok ([(-)] $one), M, '... with (-)';
}

for '(<+)', '(>+)', '≼', '≽' -> $op {
    throws-like "set(1) $op set(1, 2)", Exception,
        message => /'removed in v6.d'/, "$op is gone from 6.d";
}
