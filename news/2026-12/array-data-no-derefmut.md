# `ArrayData` no longer derefs mutably

ADR-19506 slice 3. `ArrayData` implemented `DerefMut` to `[Value]`, so `node[i] = v`,
`node.iter_mut()` or `&mut node[i]` wrote an Array element without naming any writer, past the
ADR-0049 `Nil` decay and past the `check-array-writes` ratchet. The impl is gone; reads keep
`Deref`. The 52 writes that used it now name `live_mut()`, so every raw element write outside
`src/value/` is counted, and the per-file baselines in `scripts/array-writes.d/` record them;
moving each onto the store primitive lowers its file's baseline. A table-driven test pins a
`Nil` stored through every Array writer (`push`, `unshift`, `append`, `prepend`, `splice`,
`STORE`, list, slice and element assignment, `ASSIGN-POS`, `is default`, chained subscript,
`is rw` accessor, `state`, typed) against raku.
