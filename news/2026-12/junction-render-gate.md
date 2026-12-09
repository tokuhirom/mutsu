# A Junction's `.gist`/`.raku` need no VM gate

Both method opcodes forced a Junction's `gist` and `raku` past the native
method entry by name. `Junction`'s own rows already render each eigenstate by
its `gist`/`raku` for every call route, so the two gates are gone (ADR-11276
§9.250). Behaviour is unchanged.
