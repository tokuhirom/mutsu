# A loop kernel runs `$o.m()` with a constant method, and `@a.elems`

Two rows of `benchmarks/micro/primitive-ops.py` (#14633) now run inside the native loop kernel
instead of the JIT body with a full call per iteration (callgrind slope, profiling build; the
empty loop is 12 instructions per iteration):

| loop body | before | after |
| --- | ---: | ---: |
| `$t = $o.m();` with `method m() { 1 }` | 1,544 | 24 |
| `$t = @a.elems;` | 1,720 | ~13 |

**Constant methods.** A loop kernel (ADR-22416 D4) inlines a call only when the method's kernel
runs on the numeric lane. That lane required a numeric operator last, so a body that is a single
`Int` or `Num` constant was not numeric. A one-constant kernel has no read to check, and its value
is the constant on either lane, so it now counts as numeric. The guards are those of every
inlined call.

**`@a.elems`.** On an array the loop only reads, the kernel already holds an element view (a
pointer and a length) resolved at entry. `.elems` is now one load of that length. At entry, the
built-in site call (`vm_builtin_site_call`) is run once and must answer that same length, so a
wrapped, augmented or `find_method`-intercepted `.elems`, a composed receiver, or anything whose
answer differs keeps the generic path. A kernel runs no user code and never resizes an array it
reads, so the answer holds for the run.
