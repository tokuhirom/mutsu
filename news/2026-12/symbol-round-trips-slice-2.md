# Most Symbol round trips gone from hot runtime paths

The second slice of #22593 removes most of the remaining conversions between
interned `Symbol`s and strings on hot runtime paths:

- About 900 call sites that built a `String` with `Symbol::resolve()` only to
  borrow, compare or search it now borrow the symbol's `&'static str`.
- `Symbol::as_str` keeps only its slot read inline; the table fallback is out
  of line, so the read inlines into its callers.
- A method's parameter nominal types and its `--> T` return spec are interned
  once per method (`MethodDef` memo) instead of looked up per call.
- `&name` reads and calls pass the call site's interned name through.
- `Symbol::intern_static` memoizes text that lives for the whole process
  (built-in type names, owner chains) by address, so a repeat hashes one
  integer instead of the text.

On a 70x70 Grid-graph shortest-path run, the share of
`Symbol::{intern, lookup, resolve, as_str}` fell from 4.1% to about 1.7% of
all instructions (5.2% before #22593's first slice).
