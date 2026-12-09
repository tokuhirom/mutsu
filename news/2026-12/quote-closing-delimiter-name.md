# A closing bracket after `Q` no longer opens a quote

A closing bracket (`)`, `]`, `}`, `>`, `»`) is never a quote's opening
delimiter. Rakudo reserves that use. mutsu read `Q)` as the start of a `Q`
quote that ran to the next `)`, so `package Q { }; my @o; @o.push(Q);
@o.push('later')` failed to parse with "Confused" (#20655). `Q` before a
closing bracket is now the bare name, as on rakudo.
