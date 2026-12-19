# A `for` loop's `|c` parameter binds a Capture

`for 1, 2 -> |c { say c }` printed `1` and `2`: the loop's own binder knows
positional parameters only, so the lone capture was bound to the element itself.
After a positional (`-> $a, |c`) the capture was not bound at all and read as
`Any`. It now prints `\(1)` and `\(2)` as rakudo does, and `-> $a, |c` binds
`\()` (#22777).
