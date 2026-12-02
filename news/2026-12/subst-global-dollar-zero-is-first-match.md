# `$0` after a `:g` substitution is the first Match

After `.subst(..., :g)` or `s:g///`, `$/` is the List of every Match, so `$0` is `$/[0]`, the
first Match with its own captures, and `$1` the second. mutsu published the first Match's
captures instead, so `$0` read `｢a｣` where rakudo reads `｢a1｣` (#19861). `:x(N)` leaves a List
too and had the same problem.

`publish_subst_capture_env` now publishes a List `$/`'s elements as `$0`, `$1`, .... A single
substitution still publishes its Match's captures. A key subscript on that List, `$<n>`, now
fails naming the type `List` (as rakudo's does), not `Array`.

`t/regex/subst/subst-global-match-list-numbered-vars.t` pins both, checked against rakudo.
