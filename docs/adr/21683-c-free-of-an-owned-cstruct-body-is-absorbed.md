# ADR-21683: A C `free()` of a CStruct body mutsu owns is absorbed

- **Status**: Proposed
- **Date**: 2026-12-13
- **Deciders**: tokuhirom, Claude
- **Issue**: [#21683](https://github.com/tokuhirom/mutsu/issues/21683)
- **Amends**: [ADR-11209](11209-cstruct-new-allocates-native-storage.md) §3 ("Ownership is the
  object's lifetime")

## 1. Context

ADR-11209 gives every Raku-allocated `is repr('CStruct')` / `CUnion` object a native body: a
zeroed byte block that mutsu allocates with its own allocator (a `Vec<u8>`, jemalloc in a release
build) and frees when the last alias of the object dies.

Some modules hand that body to the C allocator themselves. NativeHelpers::iovec (REA sweep, red):

```raku
class iovec is repr('CStruct') is rw is export {
    has Pointer[void] $.base;
    has size_t $.elems;
    sub free(Pointer) is native { ... }
    method free(iovec:D:) { free(nativecast(Pointer[void], self)) }
}
```

MoarVM allocates a CStruct body with `calloc`, so this `free` is a valid C call there, and the
test passes (MoarVM would free the body again when it collects the object, but the test process
exits first). In mutsu the address is inside a block libc never allocated, so `free` aborts the
process with SIGSEGV in `__libc_free`. The crash is not catchable, so `lives-ok { $iovec.free }`
cannot even report it.

## 2. Decision

**A native call to the C function `free` whose one argument points at the body of a CStruct /
CUnion object that mutsu allocated and still owns does not reach C. It returns as a `void` call
would, and the object keeps its body until it dies, when mutsu releases it once, as before.**

1. *Which calls.* A `sub` declared `is native` (no explicit entry address) whose C symbol is
   `free`, called with one argument.
2. *Which argument.* The body-owning object itself, or a cast of it
   (`nativecast(Pointer[void], $struct)`, which keeps its source object, `keep_cast_source`), when
   the argument's C address equals that object's body address. Any other pointer (memory C or
   `malloc` gave the script) is passed to `free` unchanged.
3. *What stays the same.* §3 of ADR-11209 still holds for every other case: the body lives as
   long as the object. Reading a field after the absorbed `free` reads the still-valid body, where
   Rakudo would read freed memory (undefined behaviour there, defined here).

## 3. Alternatives considered

- **Allocate bodies with `calloc` and let the object give up ownership when C frees it.** This
  copies MoarVM's allocator, but mutsu would then have to stop releasing the body at the object's
  death after a `free` (track a "released" flag on every body), and any read after `free` becomes
  a use after free in mutsu's own process. It also changes the allocator of every CStruct for one
  pattern. The absorbed call gives the same observable result for the test (the call returns, the
  memory is eventually released) with no new unsafety.
- **Keep the crash and record it as an accepted divergence.** The script is trusted, so a crash is
  not a security issue (`docs/security.md`), but NativeHelpers::iovec would stay red and the 2.0
  goal is an ecosystem that passes fully.
- **Allocate with `calloc` and never free.** Every CStruct `.new` in a loop would leak; ADR-11209
  §4 already rules this out.

## 4. Consequences

- NativeHelpers::iovec `t/01-basic.rakutest` passes (6/6); before, the process died at test 5.
- A plain `nativecast(Pointer, $obj)` now keeps `$obj` alive like the `Pointer[T]` cast already
  did, which is what lets the check see the owning object.
- One string comparison per native call (`spec.symbol == "free"`), and an O(1) attribute probe
  only for a one-argument `free`.
- A C `free` reached some other way (a C function that frees a struct pointer it was given, a
  `free` called through a function pointer) still reaches libc and still crashes, as before.
  Those were not seen in the ecosystem.

## 5. Implementation status

| Slice | State |
| --- | --- |
| absorb `free(owned body)` in `call_native_with_out_args` | Done (`is_owned_body_pointer` in `src/runtime/cstruct_body.rs`) |
