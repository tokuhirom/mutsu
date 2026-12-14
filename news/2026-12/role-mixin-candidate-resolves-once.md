# A parametric role mixin selects its candidate once

`$x does R[...]` and `$x but R[...]` resolve the role candidate once per mixin.
Before, the mixin, its pun class and the pun's parent composition each resolved
`R[args]` again, and every resolution bound the selected candidate's signature
twice (a trial binding, then the real one). A candidate's `where` clause ran
eight times for one mixin; it now runs twice, as in rakudo.

The resolution is scoped to one mixin, keyed by the role and the identity of
its argument values. The selected candidate's parameter values are read from
its trial binding.

NativeCall's `is native` trait does `$r does NativeCall::Native[$r, $lib]` for
every native routine, so a module such as Readline (280 of them) loads faster
(#18003).
