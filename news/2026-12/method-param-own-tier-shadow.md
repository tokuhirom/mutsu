# A method parameter no longer copies the frame env to hide a caller's lexical

The compiled fast method path keeps a plain scalar parameter in its slot
only, unless the frame env already holds a name the parameter must shadow
(a class-body static or a role binding). That check walked the whole env
chain. The method's frame overlay sits over the caller's env, so a caller
lexical with the same name counted too. NativeCall's
`postcircumfix:<[ ]>(CArray:D \array, $pos)` calls `ASSIGN-POS($pos, …)`,
so every `CArray` element store copied the empty frame overlay and
inserted `$pos` (about 4.5k instructions).

The check now asks the frame's own overlay, where the statics and role
bindings live. A by-name read the slot leaves uncovered (`EVAL`, `::()`,
`needs_env_sync`) still keeps the parameter in the env, and `CALLER::`
reaches only dynamic variables, which always stay in the env.

Per `CArray` store, `insert_fast_param_values_by_name` drops from 4.5k to
0.3k instructions, and the `ASSIGN-POS` call from 21.1k to 15.1k (#21074).
