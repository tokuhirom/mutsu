# A builtin operator's routine value no longer re-resolves its name per call

`@list.min(&[cmp])`, `.max(&by)` and every other place that calls a routine
value through `call_sub_value` looked the operator's name up on each call
(resolve the function, probe for a proto and multi candidates, then
`call_function`), about 11.6k instructions per comparison. The code-var call
path already ran a plain builtin operator's body directly through
`try_plain_infix_routine_value` when no user routine, proto or candidate
overrides it; `call_sub_value_container` now takes the same shortcut.

ParaSeq's `min` falls back to `self.Seq.min(&by)` with `&by = &[cmp]`, so the
parallel `.min` in its `t/31-min.rakutest` went from 8.1G to 6.3G instructions
on a 200,000-element repro; `@l.min(&[cmp])` on that list drops from 0.14 s to
0.03 s (rakudo 0.027 s). The rest of that test's gap is the per-element pull of
ParaSeq's own iterator (#22274).
