# Wrong programs are refused where rakudo refuses them

About 450 wrong one-line programs were compared with rakudo. Several ran
silently and are refused now: a second `CATCH` or `CONTROL` in one block, a
`unit` declaration after other declarations, a statement keyword without its
block (`loop`, `gather`, `do`), `5a`, and a call of an undeclared routine whose
name starts with `_`.

Some correct programs were refused and work now: `unit class A { ... }` is an
ordinary block form, and a regex may hold an empty branch written `||||` or
`&& &`. `/a||||b/` had ended in an internal error.

The message and the place shown for about a hundred more errors agree with
rakudo's: glued words after numbers, null regexes, character escapes in
strings, placeholders outside a block, unknown traits on parameters and
variables, and invocant markers.

`EVAL` no longer retries a failed source without its outer brackets:
`EVAL '[$n++, die 3]'` ran its code twice, and `EVAL '[my $x = 5; $x + 1]'` gave
`6` instead of `[5, 6]`.
