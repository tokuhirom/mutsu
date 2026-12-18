# Fewer Symbol-to-string round trips on hot runtime paths

Hot runtime paths turned interned `Symbol`s back into `String`s and interned
fixed strings again on every call (#22593). This first slice removes the
largest of them:

- Truthiness of an object (`Value::truthy`, the VM's `instance_truthy`), the
  raw-invocant class name and the native-function table borrow the symbol's
  `&'static str` instead of allocating its name.
- The `is rw` argument gate looks a method's name up in the chunk's interned
  constant table instead of copying and re-interning it, and the method
  return-type fast lane takes the owner class as a `Symbol`.
- About 1,400 `Symbol::intern("literal")` calls in the runtime and core value
  crates are now `sym!("literal")`: one `OnceLock` read instead of a hashed
  thread-local probe and a string compare.

On a 70x70 Grid-graph shortest-path run (Anton's application benchmarks), the
share of `Symbol::{intern, lookup, resolve, as_str}` fell from 5.2% to 4.1% of
all instructions.
