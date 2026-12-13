# A `where` on an array or hash attribute checks each element

`has Pair @.checks where .value ~~ Str` now checks each element of the array (each value of a hash
attribute), as rakudo does, instead of running the predicate on the whole collection and failing
with `expected <anon> but got Array` (#21857). The REA dist Log::Any died on this in its filter tests.
