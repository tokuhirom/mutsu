# ADR-22471: A call to an `is native` routine and a typed `CArray` element read run as VM intrinsics of the pinned NativeCall

- **Status**: Proposed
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

## 3. Consequences

- **Expected gain.** A native call drops from ~133k to about the FFI's ~13k plus a routine call
  (~20k in all). A typed `CArray` read drops from ~79k to a few thousand. Find-clusters'
  `euclidean-distance` call should fall by about a quarter, and Trie-creation-native by up to a
  third.
- **The Rust mirrors reviewed upstream code.** The intrinsic is correct only for the pinned
  text. The pin test (ADR-18012 amendment 2) and a second one for `Types.rakumod` fail on any
  edit, so re-vendoring forces a review of both closures in the same PR. Until the pins are
  updated, the general path runs: speed is lost, correctness is not.
- **Parity test.** Each intrinsic gets a test that runs the same calls with the kill switch on
  and off and compares results and exceptions: arity errors, callbacks, `--> Foo:D` return
  constraints, a `.wrap`ped native routine, `nativecallrefresh`, a user `CArray` subclass with
  its own `AT-POS`, and reads past the end.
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
