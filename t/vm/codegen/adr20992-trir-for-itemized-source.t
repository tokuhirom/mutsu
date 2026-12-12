# ADR-20992 B.2: a TRIR `for` over an itemized aggregate -- `$[1, 2, 3]` held
# by a Pair, a `$`-wrapped hash -- runs one iteration over the item, as the
# untyped loop (`value_to_list`) and rakudo do. TRIR's `ForInit` iterated
# such a value through its `.iterator` and ran once per element.
#
# Each routine is called twice: the first call is untyped, the second runs
# its TRIR chunk.
use Test;

plan 6;

sub count-value(\list --> Int) {
    my int $n = 0;
    for list.value {
        $n = $n + 1;
    }
    $n
}

for ^2 -> $i {
    is count-value((x => $[1, 2, 3])), 1, "an itemized Array is one item (call $i)";
    is count-value((x => [1, 2, 3])), 3, "a plain Array is its elements (call $i)";
    is count-value((x => $%(a => 1, b => 2))), 1, "an itemized Hash is one item (call $i)";
}
