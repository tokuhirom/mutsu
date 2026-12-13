# A slot method frame may call a method with computed arguments

The slot method frame (ADR-18393) admitted a method call in its body only with no arguments
(`self.describe()`, `$s.chars`), because a slot frame keeps no readonly scope: a parameter passed on
could reach an `is rw` callee parameter unguarded. That refused every body like
`method m($a) { self.d($a + 1) }` or `$s.substr(1, 2)`.

Such a call is now admitted when every argument is a temporary the body computed (an arithmetic or
call result, a constant), never a slot's own value. A straight-line stack model over the admitted
op list decides it once per plan. A temporary given to an `is rw` parameter is refused by the callee
exactly as in the lean frame. A parameter or attribute passed on as is (`self.d($a)`) still keeps
the lean frame, whose readonly scope refuses the `is rw` bind (ADR-18393 D2 `READONLY_OBS`, the
first step of stage 2).

`for ^N { $t = $o.m($_) }` with `method m($a) { self.d($a + 1) }` and `method d($v) { $v * 2 }`
(callgrind, profiling build, warm, slope 1,000 → 3,000): 13.4k → 10.7k Ir per iteration (−20%).
A loop calling a leaf method is unchanged. `t/vm/codegen/slot-frame-call-with-temporary-args.t`
pins the admitted shapes and the `is rw` / `is raw` refusals against rakudo.
