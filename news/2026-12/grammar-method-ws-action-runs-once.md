# A rule's action runs once when its ends are computed eagerly

A backtracking rule that a grammar method could re-enter (a grammar with a
user `method ws` makes every sigspace rule such a call) has all of its ends
computed up front. Each computed end ran the rule's action, so an action that
read `$<o>` on an `<o>+ %% ','` list ran n times over up to n items, a
quadratic parse. The candidates are now filed without reducing them, and the
end the match keeps gets its action once, as in Rakudo. RDF::Turtle's
`t/03-spec-out.t` (10,000 objects) depended on this (#21970).
