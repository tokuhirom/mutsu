# `Range.int-bounds` writes the caller's variables through their containers

`Range.int-bounds($from, $to)` stores the bounds into the caller's variables.
It used to assign each one by name in the env and then queue the name for the
call site's slot-refresh drain. It now classifies each argument the way a
method's `is rw` parameter binds it (`method_container_arg_classify`): it
promotes the running frame's slot to a shared cell in place, or relays a cell
the variable already holds, and stores into that container. Only a source the
classification declines still takes the by-name route.

This is the first builtin site of ADR-19693 stage 5. A gdb probe of the
by-name branch shows no hits for plain, typed, closure-captured, routine,
method and loop variables
(`t/collections/range-pair/range-int-bounds-binds-caller-container.t`). An
array-element argument (`int-bounds(@arr[0], @arr[1])`) is still ignored, as
it was before; that is #20855.
