use Test;

# A hyper operator between two Sets, Bags or Mixes works for elements of any
# type (#23589). Rakudo answers for Str elements alone and dies with "This type
# cannot unbox to a native string" on others; see docs/rakudo-divergences.md.

plan 6;

is-deeply set("a") »+« set("b"), set("a", "b"), 'Sets of Str';
is-deeply set(1) »+« set(2), set(1, 2), 'Sets of Int';
is-deeply bag(1, 1) »+« bag(1, 2), bag(1, 1, 1, 2), 'Bags of Int';
is-deeply bag("a", "a") »+« bag("a"), bag("a", "a", "a"), 'Bags of Str';
is-deeply BagHash.new(1, 1) »-« BagHash.new(1), BagHash.new(1), 'BagHashes of Int';
is-deeply set(1, "a") «~« set(1), set(1), 'only the keys both sides have';
