# Embedding: `call` reaches the program's own routine first

`Raku::call(name, ...)` (and the C ABI's `mutsu_call`) now calls the routine
the program declared under `name` even when a builtin has the same name, as a
call inside the program does. Before, a program's `sub kv(%h)` lost to the
builtin `kv` (#22576). A name the program never declared still calls the
builtin.
