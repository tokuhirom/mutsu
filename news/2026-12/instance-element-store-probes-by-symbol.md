# An element store on an instance no longer re-hashes names per store

An element store on an instance, such as `$carray[$i] = "x"` on a
`CArray[Str]` through NativeCall's `ASSIGN-POS`, used to convert names
from strings to symbols on every store:

- the three backing-attribute probes (`is Array` / `is Hash` / baggy)
  looked their keys up by text;
- the `ASSIGN-POS` / `ASSIGN-KEY` probes interned the method name and
  looked the class name up again, although the instance already carries
  it as a symbol;
- the assign-form `postcircumfix` gate interned the operator name;
- every positional `nqp::` op the method body ran re-interned the class
  name and walked its MRO for the opaque-`IterationBuffer` check;
- the deferred-token probe looked the variable's slot up by text.

These now probe by symbol. The opaque-`IterationBuffer` answer is memoized
for the last class asked, keyed by the registry decl generation.

A `CArray[Str]` element store drops from 28,361 to 26,354 instructions
(−7.1%), and one `native-trie-insert` of Trie-creation-native from 734,540
to 714,644 (−2.7%), measured with callgrind on a warm precomp cache.
Part of #21074.
