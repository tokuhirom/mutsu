# `:temp` and `:let` work in a rule called from any pattern

`my regex r { :temp $a = 5; x $a }` changed `$a` only when the rule was the
whole of an anchored pattern, `/^ <r> $/`. Called from any other place, or
written after another atom, the declaration did nothing. Now it runs where the
match reaches it: a `:temp` is undone when the rule returns, and a `:let` keeps
its value once the rule has matched.
