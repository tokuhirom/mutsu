# The Nil and Failure protocol verdicts have their own module

The verdicts the `Nil` and `Failure` dispatch protocol steps ask (which calls
on `Nil` warn, refuse or are absorbed, and the `X::Multi::NoMatch` of
`$failure.say(1)`) lived in `vm_call_method_ops.rs` alongside the op. They are
protocol steps, not rows (ADR-21132 D2), so they now live in
`src/vm/vm_protocol_verdicts.rs`, next to `dispatch_protocol_steps`, and the
call-method op file no longer holds their method-name tests. Code moved
unchanged; no behaviour changes.

Part of #11276 and #21132 (D6 condition 2).
