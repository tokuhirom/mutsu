# A method's repeated reads of a module's file-scope lexical stop walking the by-name chain

A method body has no upvalue array, so its read of its module's file-scope `my` or
`my constant` (Text::CSV's `$opt_v > 8 and progress(...)`) fell back to the by-name chain on
every read: the alias, routine-scope and frame guards, then two string-keyed probes of the
compunit's lexical bucket. That cost about 2.4k instructions per read.

The first such read of an activation now keeps the cell it resolved to in a small per-activation
memo (`src/vm/vm_upvalue_unit_memo.rs`), and later reads of the same site read through the cell.
The memo is dropped when the unit-lexical store changes (a rebind anywhere bumps its generation)
and is not used while a guard that can change in the middle of a call holds (a running `for`
parameter of the name, an atomic variable, an rw-return context).

A method looping over a module's file-scope `my` went from 2,419 to 894 instructions per
iteration (profiling build, callgrind slope); the read itself is about 130. Text::CSV's `parse`
is 1.7% cheaper per row, and the by-name fallback no longer shows in its profile (#18274).
