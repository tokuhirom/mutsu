# Leaf string methods run as method kernels, without a frame

Method kernels (`src/vm/vm_method_kernel.rs`) used to admit only closed arithmetic. They now also take the *leaf* bodies of ADR-19537 D3, so these methods from `benchmarks/bench-class.raku` run with no frame, binder or dispatch:

```raku
method describe()  { $.name ~ " has " ~ $.legs ~ " legs" }
method bark()      { return "Woof!" }
method full-info() { self.describe() ~ " (" ~ $.breed ~ ")" }
```

A kernel's value stack now holds plain `Int`, `Num` and `Str` values. The new ops are:

- a string constant;
- `~`;
- a zero-argument method call on `self`.

**`~`** goes through `str_prim::concat`, the routine the `~` operator's plain-operand path calls. At every `~` the kernel checks the same gates that path checks: no user `^find_method` and no user `infix:<~>` in scope. Any operand that is not a plain `Int`/`Num`/`Str` makes the kernel bail. That covers a Rat, a big integer, an allomorph, a `Str` subclass instance, `Nil` and an Array, which the generic path stringifies itself.

**A call on `self`** is read through the accessor lane when it names a generated accessor. Otherwise it runs the kernel of the method-call plan that the plan table holds for `(receiver class, method, no arguments)`. That is the plan the dispatch tail decided for exactly that call under the current registry, so the following are all seen:

- a subclass override;
- a runtime mixin;
- `augment`;
- a MOP-added method.

The callee must never have been wrapped, and the chain stops two levels deep.

A body that is a single constant is now admitted too.

As before, a kernel that cannot finish bails before any effect, and the call runs on the slot frame from unchanged state.

Callgrind, profiling build, `BENCH_DET=1`, against the branch's merge base:

| benchmark | before | after |
| --- | ---: | ---: |
| `bench-class` | 372.0M Ir | 270.8M Ir (-27.2%) |
| `method-call` | 202.7M Ir | 203.2M Ir (+0.3%) |

Wall clock (release build, `@section`, best of 5): bench-class 32.7 ms → 22.6 ms.
