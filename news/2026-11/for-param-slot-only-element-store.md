# A `for` body that stores `@a[$i] = $v` binds its parameter in the slot only

A `for ... -> $i` loop binds its parameter only in its slot, skipping the
per-iteration env binding and readonly mark, when its body provably cannot
observe the binding (`param_alias_unobservable`). The allow-list admitted
`%h{$k} = $v` but not its positional twin, so a body that fills an array,
like `bench-threads`' writers (`@slots[$t * 16 + ($i +& 15)] = ...`), paid a
`rebind_sym` of `$i` on every iteration (#19406).

An element store into an `@` variable is now admitted for a named parameter:
like the hash store, it hands on the operands' values and writes an element,
never the parameter's binding. The implicit topic keeps refusing it, because
the topic aliases the source's element and a store through another name of the
source would show. `t/routines/signature/for-param-element-store-slot-only.t`
pins the stores, an outer variable of the same name, the readonly parameter,
stores into the source array seen by later iterations, closures, four threads
and an `EVAL` that reads the parameter by name.
