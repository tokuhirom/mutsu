# A `Class.new(k => v)` site remembers its construction plan

`Dog.new(name => "Rex", legs => 4, breed => "Lab")` takes the construction
kernel's Pair-free lane. Until now, every call asked again which plan the
constructor lane holds for the class and which kernel serves the call's
keys. Those questions cost a generation refresh, two hash probes, the
`^find_method` and `.wrap` latches, a mutex and a key-set match.

For one call site the answers depend only on the receiver class and the
site's keys. The site now keeps them in a memo, which lives inside the
native constructor plan cache:

- every plan insert or clear (each class-shape change) drops the memo;
- the memo is used only while the registry write generation and the spec
  gate epoch are the ones it was built under.

Each call still checks the receiver class, the keys in order and every value.

The site's receiver test also uses a new typed `Package` peek instead of
decoding the word through `view()`.

Per `Dog.new`, 6,125 → 5,774 Ir (−5.7%). On bench-class under `BENCH_DET`,
148.3M → 145.2M Ir (−2.1%).
