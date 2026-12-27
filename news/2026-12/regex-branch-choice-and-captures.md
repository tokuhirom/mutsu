# Regexes: which branch `|` takes, and what a branch not taken captures

Comparing thousands of generated regexes with Rakudo showed these differences (#24924), now gone:

- `|` and `proto token` no longer measure past a method call of a built-in rule (`<.ident>`, `<.alpha>`, `<x=alpha>`, `<?wb>`, `<?same>`). `['if' | <.ident>]` takes `if` for `ifx`. The plain `<ident>` and `<alpha>` still count.
- A capture is a list when it is one in any branch: `"n" ~~ /(n) | (\d)+/` gives a list in `$0`.
- `<x=[0..9]>?` that matches nothing captures nothing.
- `<?before …>` may hold `>>`, `<<`, `<(`, `)>` and code with a `>` in it.
- `'(' ~ ')' <.ws>` compiles.
- `:ov` with `<(` continues one character after where the last match starts.
