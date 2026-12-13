# A `"` in a `<?[…]>` class or a `q[…]` quote inside a regex code block

The scan that finds where a regex code block ends (`{ … }`, `<?{ … }>`) took
a `"` for the start of a string in two places where it is literal: inside a
`<?[ … ]>` character-class assertion of a regex nested in the block, and
inside a `q[ … ]` / `q{ … }` / `Q< … >` quote. The block then ran past its
end, and Spit's `S:g!…<?{ .match(/^<?[\\$"`]>/) }>…!\\$/!` did not parse, so
`Spit::Sh::ShellElement` did not load (#21791).

Both scanners now treat `<?[` like the other class openers and skip a
`q`/`qq`/`Q`/`qw` quote with a bracketing delimiter whole. `q(…)` stays a
call.
