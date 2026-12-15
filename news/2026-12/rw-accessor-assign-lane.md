# `$obj.attr = v` through a plain `is rw` accessor skips the call ladder

An assignment through a generated `is rw` accessor (`$t.day = 5`) compiles to a
call of the internal lvalue builtin. That call went through the whole routine
dispatch ladder (light-call caches, lexical overrides, the native routine table,
carrier bookkeeping) and then through the builtin's twenty-odd lvalue shapes
(wrapped and private methods, raw invocants, CStruct fields, `AT-POS`/`AT-KEY`,
built-in `rw` rows, class-level attributes, delegation, `FALLBACK`) before it
stored the value: about 30k instructions per assignment.

The VM now recognises the common case at the call site: an instance receiver
whose class's generated accessor wins dispatch for the name (memoized per
registry generation, the same gate the fast accessor read uses), an `is rw`
`$` attribute whose slot holds a plain value, nothing wrapped, and a plain
item to store. It runs the attribute's type and `where` check and itemization
exactly as the builtin's accessor branch does and writes the slot. Everything
else (`Nil`, aggregates, Proxies, bound slots, `self`, deep-readonly targets)
takes the general path unchanged.
