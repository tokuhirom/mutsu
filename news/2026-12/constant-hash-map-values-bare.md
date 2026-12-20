# `constant %x = (k => (1, 2))` stores bare Map values

A `constant %x` initialized from a list of pairs built a Hash and tagged it
`Map`, but kept the Scalar container the Hash store put around a List value:
`my constant %C = (k => (1, 2), j => 3); %C.raku` showed `:k($(1, 2))`, and
`for %C<k>` iterated once. The values are now deconted as `.Map` does, so it
prints `Map.new((:j(3),:k((1, 2))))` as in rakudo.
