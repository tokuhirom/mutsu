# Interning a name costs less, and hot paths ask for it less often

The third slice of #22593 goes after the `Symbol::intern` and `Symbol::lookup`
calls that remained on Anton's application benchmarks:

- `Symbol::intern` and `Symbol::lookup` first check a small per-thread memo
  keyed by the address and length of the text they are given. Most names
  reach the interner from storage that outlives the call (a chunk's local
  names, a parameter's name, the interner's own text handed back by
  `Symbol::as_str`), so a repeat skips the string hash and the table probe. A
  hit is always confirmed against the symbol's own text, so a reused heap
  address cannot answer with the wrong symbol.
- A by-name env write interns its name once instead of once per probe, and
  passes the symbol on to the `our`-variable and shared-variable stores.
- Method and closure calls hand the binder their parameter names already
  interned, as named routine calls did, and a parameter default is scoped by
  symbol.
- Checks that can only succeed for a qualified name (`Foo::bar`) test for a
  `:` before looking the name up, and the readonly set answers an empty set
  without a lookup.
- A text method or a list method (`.all`, `.unique`, ...) on a plain built-in
  value, an unconsumed `Seq` included, walks the catalog's interned MRO
  instead of rebuilding the MRO as strings per call.
- About 300 `attributes.as_map().get("literal")` reads use a `sym!` constant.

Measured with callgrind against a build of the same `main` commit:

| run | all instructions | `Symbol::*` share |
|---|---|---|
| Grid-graph shortest path, 70x70 | 16.37G -> 16.24G (-0.8%) | 1.77% -> 0.60% |
| 1D-integrals (full) | 40.76G -> 39.52G (-3.0%) | 4.83% -> 1.74% |
