# A nested sub's free-variable slots are no longer seeded by name on every call

ADR-18244 stage B gives a routine-nested sub one hidden local per free variable it reads, such as `@out` or `$comma` in JSON::Fast's `jsonify`. Each read goes through that slot (`GetLexFree`), and every frame opens the slot empty. The light call path seeds a non-parameter local from the caller's env by name unless the local is marked `fresh_local`. The hidden slots were not marked, so every call walked the whole env chain once per slot, looking for a name like `__mutsu_lexfree_@out` that no binding ever has.

The hidden slot is now a fresh local. Measured with callgrind on the profiling build (warm cache) against main@3f3eae13:

- `bench-json-fast-encode`: 325.7M → 323.3M instructions (−0.73%);
- `bench-json-fast-decode`: 784.7M → 781.0M instructions (−0.47%).

The seeds that remain in `jsonify` come from the topic temporaries of its `with` block. They are recorded on #8673.
