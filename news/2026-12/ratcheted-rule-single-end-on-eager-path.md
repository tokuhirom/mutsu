# A rule or token no longer runs its `||` fallback speculatively

A `rule` or `token` returns a single match: no caller can backtrack into it.
The frame path already committed to that one match, but the eager path did
not. The eager path walks a subrule call when the engine cannot prove that
the call is free of left recursion, for example when a proto has a candidate
that calls a method. That path collected every end of the body, and to find
the later ends it backtracked into the body's `||` alternations. A
`[<identifier> || <.panic("identifier")>]` therefore ran its `panic` even
though `<identifier>` had matched. The panic's die was kept as a pending regex
error, and the next smartmatch inside an action rethrew it.

Now a `rule`/`token` candidate is walked for its first end only, whatever the
caller's ratchet. Every Alma program that declares a `func` or `macro` used
to die with `X::Syntax::Missing`, and these programs now parse (#20715).
