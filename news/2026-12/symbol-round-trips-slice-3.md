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
- A text method on a plain built-in value walks the catalog's interned MRO.
- About 300 `attributes.as_map().get("literal")` reads use a `sym!` constant.

On a 70x70 Grid-graph shortest-path run, the share of
`Symbol::{intern, lookup, resolve, as_str}` fell from about 1.7% to 0.65% of
all instructions.
