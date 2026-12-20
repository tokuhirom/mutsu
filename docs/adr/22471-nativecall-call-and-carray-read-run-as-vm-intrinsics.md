# ADR-22471: A call to an `is native` routine and a typed `CArray` element read run as VM intrinsics of the pinned NativeCall

- **Status**: Accepted (2026-12-17, by tokuhirom, as proposed)
- **Deciders**: tokuhirom, Claude
- **Issue**: [#22471](https://github.com/tokuhirom/mutsu/issues/22471)
- **Related**:
  - [ADR-11203](11203-nativecall-runs-upstream-via-the-backend-neutral-path.md): NativeCall runs
    upstream verbatim through its backend-neutral path. This ADR keeps that and adds an intrinsic
    for two of its hot paths (§2).
  - [ADR-18012](18012-precompiled-modules-replay-recorded-begin-time-state.md) amendment 2: the
    pinned-hash allow-list of the shipped NativeCall. This ADR reuses its pin and its rule that
    an edit to the file turns the shortcut off until it is reviewed again.
  - [#21074](https://github.com/tokuhirom/mutsu/issues/21074): Raku-Application-Benchmarks.

## 1. Context

### 1.1 Where a native call spends its time

ADR-11203 runs upstream NativeCall verbatim. mutsu has no `dispatch_v`, so `setup-nativecall`
takes the backend-neutral path. It binds this closure as the routine's `$!do`:

```raku
my $replacement := -> |c {
    self!setup unless nqp::unbox_i($!call);
    my Mu $args := nqp::getattr(nqp::decont(c), Capture, '@!list');
    my int $nr-args = nqp::elems($args);
    self!arity-error(c) if $nr-args != $!arity;
    if $!any-callbacks { ... replace each Code argument by its $!do ... }
    my $result := nqp::nativecall($!rettype, self, $args);
    nqp::eqaddr(nqp::decont($!ret-constraint), Mu)
      || $!ret-constraint.ACCEPTS($result)
      ?? $result
      !! X::TypeCheck::Return.new(:got($result), :expected($!ret-constraint)).throw
}
```

Every call runs this closure in the interpreter. Measured on main c14955d0 (profiling build,
callgrind, per-call difference between N=1200 and N=200 calls), for a C
`double EuclideanDistance(double*, double*, int)` called with two `CArray[num64]`:

| part of one call | Ir |
|---|---:|
| whole call | 133k |
| `nqp::nativecall` (marshalling, libffi, the C function) | 13k |
| the closure entry (`-> |c`: capture bind, frame, env) | ~25k |
| the closure body (~55 ops, five `nqp::` ops at ~4.4k each, role attribute reads) | ~76k |
| the routine call reaching the closure through the `$!do` wrap chain | the rest |

A closure that only takes `|c` costs 16k per call against 4.8k for `-> $x`, and
`nqp::getattr(nqp::decont(c), Capture, '@!list')` adds 10k. Even if general work halved those
costs, the floor for this body would stay above 60k: about five times the FFI.

MoarVM does not run this closure either. Rakudo there takes the `dispatch_v` path
(`NativeCall::Dispatcher`), where the native call is a dispatch program that spesh compiles to
the FFI call plus guards.

### 1.2 Element reads of a typed `CArray`

`use NativeCall` imports a lexical `postcircumfix:<[ ]>` family for `CArray`. A read `$c[$i]`
resolves that family, binds the winner

```raku
multi sub postcircumfix:<[ ]>(CArray:D \array, $pos) is raw is default {
    nqp::istype($pos, Iterable) ?? $pos.map: { array.AT-POS($_) } !! array.AT-POS($pos);
}
```

through the general binder, then calls `AT-POS` as a multi method of the typed role
(`NumTypedCArray`, `IntTypedCArray`, ...), whose body is one `nqp::atposref_*`. That is 79k per
read. The store went from ~31k to ~20k in #22341; the read has had no such work. Trie-creation-native
spends 35% of its run in this family.

### 1.3 Who pays

Every NativeCall binding pays §1.1 per call: DBIish, OpenSSL, IO::Socket::SSL, Gnome::*,
MagickWand, Readline, and the REA native modules. In the application benchmarks, Find-clusters
makes one native call per `euclidean-distance` (~410k per call today), and Trie-creation-native
reads `CArray` elements in its inner loop.

## 2. Decision

### D1. The native call intrinsic

When a routine is called and **all** of these hold, the VM performs the closure's work in Rust
instead of running the closure:

1. The routine's `$!do` body (`DO_BODY_HANDLE` in its wrap chain) is a closure compiled from a
   file that `is_pinned_nativecall_source` accepts (ADR-18012 amendment 2's pin), and it is the
   only entry of the wrap chain. A user `.wrap` on the routine adds an entry, so the call takes
   the general path.
2. The routine does the `Native` role of that same file, and its `$!call` is set: `!setup`
   has run. The first call of each routine, which runs `!setup`, still runs the closure.

The intrinsic then does what the closure does, in the closure's order:

- the arity check, raising through the closure's own `!arity-error` path on a mismatch (the
  intrinsic calls the private method, so the exception is upstream's);
- when `$!any-callbacks` is set, replacing each `Code` argument by its `$!do`;
- `nqp::nativecall($!rettype, self, $args)`, the same Rust function the op runs;
- the return constraint: no check when `$!ret-constraint` is `Mu`, otherwise its `ACCEPTS`
  is called and `X::TypeCheck::Return` thrown as the closure does.

The intrinsic reads the role attributes from the routine directly. It never caches them across
calls, so a later write to `$!call` or `$!rettype` (`nqp::nativecallrefresh`, a re-`setup`) is
seen by the next call.

### D2. The typed `CArray` element read intrinsic

When `$c[$i]` resolves the lexically imported `postcircumfix:<[ ]>` family and **all** of these
hold, the VM answers the read directly:

1. Every candidate of the family was compiled from the pinned NativeCall (the check
   `dispatcher_is_pinned_nativecall` already makes for the trait), and the family is not grown
   by `add_dispatchee`.
2. `$i` is an `Int` (a native `int` or an `Int:D` that fits), not an `Iterable`, a `Callable`, a
   `Whatever` or a list of indices: those take the general path.
3. `$c` is a concrete `CArray` instance whose class's `AT-POS` resolves to the candidates of
   one of the typed roles of `NativeCall/Types.rakumod` (`IntTypedCArray`, `UIntTypedCArray`,
   `NumTypedCArray`). That file gets its own pinned hash, next to NativeCall's. A user class that
   inherits from a typed `CArray` and declares its own `AT-POS` fails this condition.

The intrinsic returns the same native element reference `nqp::atposref_*` returns, so `is raw`
callers and stores through the result keep working. Elements of `TypedCArray` (structs,
pointers, strings), which return a `Proxy`, are not covered.

### D3. What stays

- `NativeCall.rakumod` and `NativeCall/Types.rakumod` stay verbatim (ADR-11203). Nothing here
  edits them.
- Every Raku-level line still runs where the conditions fail: the first call, a wrapped
  routine, an edited NativeCall, a user subclass, a slice, a non-typed `CArray`.
- A kill switch, `MUTSU_NATIVECALL_INTRINSICS=0`, turns both intrinsics off, for bisecting and
  for the parity test.

### D4. Why the intrinsics are equivalent, and where they step aside

**What D1 replaces is only the closure's own control flow.** Everything that converts values
lives in `nqp::nativecall`, which both paths call with the same `($!rettype, self, $args)`:
`is rw` arguments and their write-back, `Pointer`/`CStruct`/`CUnion`/`CArray` arguments,
callback arguments (once replaced by their `$!do`, as the closure does), return conversion and
`Str` encoding (`is encoded`). Equivalence there holds by construction, not by a second copy of
the marshalling. What D1 itself does is the closure's six steps, in order:

| closure step | D1 |
|---|---|
| `self!setup unless nqp::unbox_i($!call)` | not run: D1 applies only when `$!call` is set, else the closure runs |
| `@!list` of the capture, `nqp::elems` | the positional arguments of the call; a call with any named argument goes to the closure |
| `self!arity-error(c)` on a count mismatch | calls the same private method, so the exception type and message are upstream's |
| the `$!any-callbacks` loop | the same loop: each argument whose decont is a `Code` is replaced by its `$!do` |
| `nqp::nativecall(...)` | the same Rust function the op runs |
| return constraint | `Mu` skips it; otherwise `ACCEPTS` is called on `$!ret-constraint` and `X::TypeCheck::Return.new(:got, :expected).throw` is raised through the same class |

**Late resolution.** `is native` library lookup, `is symbol`, mangling and the entry point are
resolved in `!setup`, under its `$setup-lock`. D1 never runs before `!setup` has set `$!call`, so
the first call of every routine (and every call after `$!call` is reset) takes upstream's path
and its lock.

**Threads.** After setup the closure takes no lock; it reads the role attributes and calls the
FFI. D1 reads the same attributes at the same point of the call, so concurrent calls behave as
they do upstream. D1 keeps no state of its own.

**The guard is evaluated at the start of every call** and nothing is cached between calls:

- a `.wrap` adds a wrap-chain entry, so the next call fails condition D1.1 and runs the chain;
  an unwrap restores it;
- a later `does` on the routine changes the routine value the call reads its role and attributes
  from; if `Native` is no longer the pinned role's mixin, the call is general;
- a re-`setup` or `nqp::nativecallrefresh` that clears `$!call` sends the next call to the closure;
- a call already in progress finishes on the path it started on, as a running closure would.

**Not misapplied to look-alikes.** The test is by origin, never by name or shape: the `$!do`
body must be compiled from a file whose content hash equals the pin, and the `Native` role on the
routine must be the role declared in that same file (its declaring source file, as ADR-18012
amendment 2 checks candidates). Another module's role or closure named `Native` has another source
file. A NativeCall edited in place, or a re-vendored one, changes the hash and turns D1 and D2
off together until the review is redone.

**D2 and user overrides.** D2 needs every candidate of the lexical `[ ]` family to come from the
pinned file, so a user `postcircumfix:<[ ]>` candidate in scope makes the read general. It needs
the receiver class's `AT-POS` resolution to land on the pinned `Types.rakumod` typed role, so a
subclass with its own `AT-POS`, a role that supplies one, or a `.^add_method('AT-POS', ...)`
makes the read general. The resolution check is answered by the method cache that the call would
use anyway, so it moves with the same invalidation.

## 3. Consequences

- **Expected gain.** A native call drops from ~133k to about the FFI's ~13k plus a routine call
  (~20k in all). A typed `CArray` read drops from ~79k to a few thousand. Find-clusters'
  `euclidean-distance` call should fall by about a quarter, and Trie-creation-native by up to a
  third.
- **The Rust mirrors reviewed upstream code.** The intrinsic is correct only for the pinned
  text. The pin test (ADR-18012 amendment 2) and a second one for `Types.rakumod` fail on any
  edit, so re-vendoring forces a review of both closures in the same PR. Until the pins are
  updated, the general path runs: speed is lost, correctness is not.
- **Parity test.** Each slice adds a `t/nativecall/` file that runs the same calls in-process
  with the intrinsic and again in a subprocess with `MUTSU_NATIVECALL_INTRINSICS=0`, and compares
  the results and the exception types and messages: arity errors, a callback argument, `is rw`
  and `CStruct` arguments, a `Str` return, `--> Foo:D` return constraints that pass and fail, a
  `.wrap`ped and then unwrapped routine, a routine that gains a role after its first call,
  `nativecallrefresh`, concurrent calls from `start` blocks, a user `CArray` subclass with its own
  `AT-POS`, a user `[ ]` candidate in scope, and reads past the end. In the slice's PR, every
  `t/nativecall/` file and the bundled NativeCall suites (OpenSSL, DBIish, IO::Socket::SSL) run
  with the switch on and off, and the NativeCall dists of the ecosystem ledger (Math::DistanceFunctions::Native,
  Readline, MagickWand, Gnome::Gtk3, the REA native modules) are swept both ways; any difference
  blocks the slice.
- **Who gains.** Every NativeCall binding, per call: D1 removes ~110k of ~133k Ir per call,
  whatever the C function does. In Raku-Application-Benchmarks (#21074), from the 12-15
  callgrind table: Trie-creation-native spends 34.8% in the imported `[ ]` (D2), Find-clusters
  makes one native call and up to three `CArray` stores per `euclidean-distance` (D1), and
  Quantile-regression-fittings (2.0%) and Find-clusters (1.9%) also read through the `[ ]`. The
  other ten scripts do not use NativeCall and gain nothing. On the ledger, the dists that call C
  in loops (Readline, MagickWand, Gnome::*, DBIish's drivers, OpenSSL) gain in proportion to their
  call counts; their load time is #18012's subject, not this one.
- **Maintenance.** Roughly 300 lines of Rust for D1 and 150 for D2, plus the second pin. The
  ongoing cost is a review of the two closures (about 40 lines of Raku) whenever `modules/Rakudo-Core`
  is re-vendored, which the failing pin test announces in the same PR.
- **No new interpreter state.** The intrinsics read attributes and the wrap chain where they
  live today. There is no cache to invalidate.

## 4. Options considered

1. **Make the general paths cheaper** (the `|c` closure entry, `nqp::getattr` on a `Capture`,
   role attribute reads, the captured multi winner's bind). This is worth doing for its own sake
   and helps every module, but §1.1's floor stays above 60k per call, five times the FFI. It does
   not replace this ADR.
2. **Implement `dispatch_v` and run `NativeCall::Dispatcher`.** That is what MoarVM does, but
   ADR-11203 rejected a dispatch-program API for NativeCall's sake. Building one to get the
   same effect as D1 is a VM design project far larger than D1.
3. **Patch the vendored NativeCall.** Rejected by ADR-11203 and `modules/Rakudo-Core/README.md`.
4. **Recognize the closure by name or shape instead of by pinned file.** A user module could
   define a closure of the same shape. The pin ties the intrinsic to the reviewed text.

## 5. Implementation plan

| slice | content | gate |
|---|---|---|
| S1 | D1, the kill switch, the parity test | per-call Ir on the `EuclideanDistance` repro before/after; t/nativecall and the bundled NativeCall suites (OpenSSL, DBIish) green |
| S2 | D2 with the `Types.rakumod` pin and its parity test | per-read Ir on a `$c[$i]` loop; Trie-creation-native callgrind before/after |
| S3 | Amendment 1: D5 (typed `CArray` element store) and D6 (`CArray[T].new()`) | per-store and per-`new` Ir; Trie-creation-native and Find-clusters before/after |

## Amendment 1 (2026-12-18): element stores and the no-argument `new`

- **Status**: Accepted (2026-12-18, by tokuhirom, as proposed)
- **Why**: S1 and S2 measured on the two NativeCall scripts of #21074: Trie-creation-native
  −17%, Find-clusters −10% (same binary, `MUTSU_NATIVECALL_INTRINSICS=0` vs on). §3 expected more
  from D2 on Trie-creation-native, but that script's 34.8% in the imported `[ ]` is element
  *stores* (`$result[$i] = $token.Str` into a `CArray[Str]`), not reads. What one word costs
  there now (callgrind, profiling build, an 8-token word):

  | step of `native-trie-insert` | Ir |
  |---|---|
  | `CArray[Str].new` | ~61k |
  | 9 element stores (`ASSIGN-POS` through the index-assign op) | ~19k each, ~170k in all |
  | the `.kv` loop, `.Str`, `elems` | ~145k |
  | `c-insert` (D1) and its `Real()` coercions | ~143k |
  | **total** | **~519k** |

  Find-clusters' `euclidean-distance` builds two `CArray[num64]` per call (`.new`, then three
  stores each). A store of a typed `CArray` element runs the pinned role's `ASSIGN-POS`, a
  one-line `nqp::bindpos_*` body, but pays ~13k of the generic index-assign layers around it
  (`exec_index_assign_expr_named_op_inner`, the straight-line method lookup and frame). A
  `CArray[T].new()` with no argument is `nqp::create(self)`, but pays ~50k of generic method
  dispatch on a mixin type object (built-in shadow checks, the multi's candidate ranking, the
  mixin method walk).

### D5. The typed `CArray` element store intrinsic

`$c[$i] = $v`, when the VM's index-assign op resolves `ASSIGN-POS` on the receiver, is answered
directly when **all** of these hold:

1. The index is an `Int` that fits a native `int`.
2. The receiver is a concrete instance whose class declares `ASSIGN-POS` itself, every candidate
   from one typed role of the pinned `NativeCall/Types.rakumod` (the D2 check, applied to
   `ASSIGN-POS`).
3. The value has the type the role's direct candidate takes: an `Int` (machine word) for
   `IntTypedCArray`, a non-negative `Int` for `UIntTypedCArray` (a negative one keeps upstream's
   path), a `Num` for `NumTypedCArray`, any value for
   `TypedCArray` (whose every `ASSIGN-POS` is `nqp::bindpos(self, $pos, nqp::decont(value))`).
   Any other value (a `Str` into an int array, which upstream coerces with `.Int`; a type
   object, which no candidate takes) goes to the general path, so coercions and errors stay
   upstream's.

The intrinsic runs the same Rust function as the candidate's `nqp::bindpos_i`/`_u`/`_n`/`bindpos`
op, with the same operands, and answers what the assignment answers today.

Where the check runs: for a target held in a plain `$` lexical (`my $c = CArray[Str].new;
$c[$i] = ...`, the shape both scripts use), at the start of the element-store op, before its
generic layers (lazy reification, shared-array striping, the package-lexical seeding); for any
other target, where the index-assign op has resolved `ASSIGN-POS` on the receiver, just before
it would call the method. A bind (`:=`) never takes it.

### D6. `CArray[T].new()` with no arguments

A method call `.new` with no arguments on a type object that is a typed `CArray` parameterization
(its class takes `AT-POS` from one pinned typed role, as D2 checks, and the first class in its MRO
that declares `new` is the pinned `Types.rakumod` `CArray` class, every candidate from the pinned
file) answers `nqp::create(self)`, which is what the `new(::?CLASS:)` candidate does.
A call with arguments, a user subclass (another class, whose `new` may be its own), and an
`.^add_method('new', ...)` take the general path. The check sits on the method-call op's
type-object path, ahead of method resolution; it reads only the receiver's class and the
registry's `new` row, so it does not touch the call-plan machinery of other method calls.

### Guards, pins and parity

D5 and D6 use D2's `Types.rakumod` pin, are evaluated at
each call, are turned off by `MUTSU_NATIVECALL_INTRINSICS=0`, and keep the vendored files
verbatim. Each slice adds a `t/nativecall/` test that compares results with raku and with the
switch off: int/uint/num/Str stores, a store past the end (the array grows), a `Str` into an int
array (`.Int` coercion), a type object stored into a `CArray[Str]` (a NULL), a subclass with its
own `ASSIGN-POS` or `new`, `CArray[T].new(1, 2, 3)`, and `.new` on a subclass.

An existing pin, `tests/carray_store_takes_straight_line_lane.rs` (#16215: a CArray store takes
the straight-line role-method lane, not a full method frame), now runs with
`MUTSU_NATIVECALL_INTRINSICS=0`. With D5 on, those stores never reach a method; the lane is still
what every store D5 declines takes, so the pin keeps guarding it.

### Expected gain, and what was measured

Per store ~19k to ~6k, per `new()` ~61k to ~10k. Trie-creation-native's `native-trie-insert`
for an 8-token word: ~519k to ~350k (about −30% of the script's hot loop); Find-clusters'
`euclidean-distance`: two `new` and six stores, ~180k of its ~330k. About 150 lines of Rust.

Measured on the implementation (branch `perf/22471-carray-store-new`, profiling build, callgrind
per op; wall times on the same binary with all four intrinsics on vs `MUTSU_NATIVECALL_INTRINSICS=0`,
two runs each):

| | before | after |
|---|---|---|
| `CArray[Str]` / `CArray[num64]` element store | ~22k / ~20k Ir | ~8k / ~7k Ir |
| `CArray[Str].new` | ~67k Ir | ~26k Ir |
| `native-trie-insert`, 8-token word | ~519k Ir | ~264k Ir |
| Trie-creation-native | 31.6 s | 16.0 s (−49%) |
| Find-clusters (`srand(7)` prepended) | 54.0 s | 38.0 s (−30%) |

S1 and S2 alone gave −17% and −10% on the same two scripts.

## Amendment 2 (2026-12-20): `.elems` on a `CArray`

- **Status**: Accepted (2026-12-20, by tokuhirom, as proposed)
- **Why**: after S1-S3, Find-clusters (`srand(7)`) still takes 15.4 s against rakudo's 9.0 s
  and rakupp's 7.0 s. Its hot routine is `euclidean-distance` of
  Math::DistanceFunctions::Native. With two `CArray[num64]` arguments, one call costs ~158k
  instructions in mutsu (17.6 µs) against 1.6 µs in rakudo. Three of those calls are
  `$v.elems` on a `CArray` (`$v1.elems == $v2.elems`, then the length argument), and each is
  ~23k: a full method frame for the pinned `method elems(::?CLASS:D:) { nqp::elems(self) }`
  of `CArray`, whose body then walks `nqp::elems`'s queue, iteration-buffer and backing-array
  probes before it reaches the C array. Those three calls are ~69k of the ~158k.

### D7. `.elems` on a `CArray` instance

A method call `.elems` with no arguments answers `nqp::elems(self)` directly when **all** of
these hold:

1. The receiver is a concrete instance (an object of `CArray`, `CArray[T]` or a typed
   parameterization; a type object goes the general way, which raises upstream's error).
2. The first class in the receiver's MRO that declares `elems` is the pinned `Types.rakumod`
   `CArray` class, and every one of its `elems` candidates comes from the pinned file (the D6
   check, applied to `elems`). A user subclass with its own `elems`, an `.^add_method('elems',
   ...)` and an `augment` take the general path.

The intrinsic runs the same Rust function as `nqp::elems` on CArray storage, with the same
operand, so its answer is the method's.

### Guards, pins and parity

As D5 and D6: D2's `Types.rakumod` pin, checked at each call (the class check is remembered for
the registry write generation, like D5's role check), off with `MUTSU_NATIVECALL_INTRINSICS=0`,
the vendored file verbatim. A `t/nativecall/` test compares with raku and with the switch off:
`.elems` of an empty, a filled and a grown `CArray[num64]`, a `CArray[Str]`, a `CArray[int32]`,
a subclass with its own `elems`, and `.elems` on the type object (an error).

### Expected gain

Per call ~23k to ~1k. `euclidean-distance` on two `CArray[num64]`: ~158k to ~95k with the other
fixes of the same branch (the `~~` type lane memo, the native entry resolved once), which need no
amendment. About 60 lines of Rust.
