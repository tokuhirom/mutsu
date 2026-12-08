# `"$<name>"` in a regex reads the capture in progress after a code block

A double-quoted regex atom that interpolates a named capture of the same
match (`'</' "$<start>" '>'`) read the regex's own `$/` before matching
started, so it was always `Nil`: the closing alternative never matched and
`.*?` ran to the end of the input. In rakudo `$/` inside a regex is updated
at each code block, which is why DOM::Tiny's rcdata and raw tokens put
`{ $ = $<start> }` before the body. Such an atom now gets a match-time thunk
when a code block precedes it, and the thunk sees the captures made so far.
Without a preceding code block it keeps reading `Nil`, as in rakudo. DOM::Tiny
parses `<title>`, `<textarea>`, `<script>` and `<style>` again (#20435, found by
the REA-only ecosystem sweep, ADR-20342).
