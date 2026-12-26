# `<y=$x>` matches any value, and `:my` starts afresh at every position

Leftovers of the work on `:my` inside a group (PR 24561), and what turned up
beside them. All of it is checked against rakudo 2026.11.

An interpolation under an alias (`<y=$x>`, `<y={ code }>`, `<y=$(code)>`,
`<y=@(code)>`) was a subrule call that looked its variable up by name. It is now
evaluated where the cursor reaches it, as `<$x>` and `<{ code }>` are, and its
match is filed under the alias:

- the code ran three times per attempt; it runs once, and sees `$0` and `$<k>`
- an `Int`, a `Rat` or a `Range` matched nothing; the text of the value is the
  pattern, and an undefined value dies as in rakudo
- a regex that an array holds by name, one that closed over a variable, and one
  in a `:my` variable lost their captures under the alias

`:i` and `:m` around an interpolation hold for a string and not inside a
`Regex`, which has its own adverbs. mutsu got it wrong both ways: `m:i/ <{ $rx
}> /` ignored case inside the regex, and `m:i/ <y=$str> /`, `<?$str>`,
`<?before $str>` and `m:m/ <{ $str }> /` minded case or marks.

`(<f(5)>)`, a call with arguments at the end of a group, was a syntax error: the
`)>` was taken for the token that ends a match early.

The declarations a pattern starts with (`/ :my $n = 1; … /`) ran once per match.
Rakudo runs them at every position it tries, so a failed attempt leaves nothing
in them. They are also written back in full now: `:my @a; { @a.push(1) }` left
`@a` empty after the match, and the block of a `when` or a `.subst` did not see
the variable at all.
