# A substitution block's `$0` is a Match, and Nil when it did not take part

Inside `.subst`'s or `s///`'s replacement block, mutsu bound `$0`, `$1`, ... to the captured
text as a `Str`. A capture that took no part in the match, from the losing alternation branch or
an unmatched `(x)?`, therefore read as the empty string, and `$0 // "none"` never fell back
(#19862). Methods such as `.from` were missing too.

`subst_match_context` now binds each `$N` to what the finished `$/[N]` holds, through the
shared `Value::pos_slot_value`: a Match, `Nil` for a capture that did not participate, an Array
for a quantified group. `t/regex/subst/subst-block-capture-vars-are-matches.t` pins it, checked
against rakudo.

The Matches stay lazy: a closure's free-variable change check compares bindings before decoding
them, and `~` and Str context stringify an unforced Match from its span. So
`.subst(rx, { 'x' ~ $0 }, :g)` still materializes no occurrence Match
(`t/regex/subst/subst-closure-match-stays-lazy.t`).
