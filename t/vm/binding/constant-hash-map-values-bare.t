use Test;

# `constant %x = <list of pairs>` stores a Map, whose values are bare: the
# Scalar containers a Hash store would give a List value must not survive
# (rakudo prints `Map.new((:j(3),:k((1, 2))))`).

plan 6;

my constant %C = (k => (1, 2), j => 3);
is %C.raku, 'Map.new((:j(3),:k((1, 2))))', 'a List value is not itemized';
isa-ok %C, Map, 'the constant is a Map';
is %C<k>.elems, 2, 'the List value keeps its elements';

my $n = 0;
$n++ for %C<k>;
is $n, 2, 'the List value iterates element-wise (no Scalar wrapper)';

my constant %A = (a => 1, b => [1, 2]);
is %A.raku, 'Map.new((:a(1),:b([1, 2])))', 'an Array value stays an Array';

my constant %G = gather { take 'x' => (1, 2) };
is %G.raku, 'Map.new((:x((1, 2))))', 'a lazy list of pairs folds the same way';
