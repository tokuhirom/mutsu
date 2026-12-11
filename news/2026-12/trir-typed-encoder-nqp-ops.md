# TRIR runs the encoder's nqp:: ops without the generic dispatch

A TRIR routine used to run `nqp::istype`, `nqp::isconcrete`, `nqp::decont`, `nqp::atpos` and `nqp::push_s` through `NqpOpGen`. That is the by-id generic dispatch: an argument vector, the op's name looked up from its id, the dispatch table's walk and a boxed result. A type-dispatching encoder such as JSON::Fast's `jsonify` runs these ops for every value it writes. They now have typed TRIR forms (ADR-20992 Part A):

- `nqp::istype(x, T)` with a type-object operand (`IsTypeO`) answers on the native bank from the same per-site cache the bytecode `NqpIsTypeC` site uses (`nqp_istype_site_answer`);
- `nqp::isconcrete(x)` (`IsConcreteO`) answers on the native bank;
- `nqp::decont(x)` (`DecontO`) and `nqp::atpos(list, i)` with a native index (`AtPosO`) run the dispatch table's own body, now shared as `nqp_decont` and `Interpreter::nqp_atpos`;
- `nqp::push_s(target, s)` (`PushSO`) appends a `Str` to a `str` array through `push_s_onto_str_array`, which the bytecode VM's direct form now calls too.

Each form serves only the operands whose answer it can give without running anything: a built-in receiver for `istype`, a raw VM array or a `$!reified` view for `atpos`, a `Str` onto `array[str]` for `push_s`. Anything else (a user-class instance, a subset type, a high-level `List`, a raw `list_s`, a non-string value) goes to the generic op with the same operands, so the answers do not change.

Measured on a call-free TRIR loop that writes `Int` elements into a `str` array, with the same per-element op mix as the encoder. Profiling build, callgrind, per-element slope between 500 and 1500 elements, 3 encodes per run: **15.77k → 8.40k Ir per element (-47%)**. JSON::Fast's encoder does not run in TRIR yet (ADR-20992 Part B), so `bench-json-fast-encode` does not move from this change alone.
