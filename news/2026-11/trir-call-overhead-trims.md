# TRIR's string ops reuse the frame's grapheme index; calls probe and drop less

Three small costs every JSON::Fast decode paid hundreds of times per document:

- **Grapheme index lookups.** Each typed string op (`nqp::eqat`, `index`, `substr`,
  `findcclass`/`findnotcclass` and `iscclass`) asked the shared per-thread cache for the
  haystack's grapheme index. That lookup is a thread-local borrow, a list probe and a refcount
  bump. The TRIR frame already keeps the text a scanner reads in its string memo (`nqp::ordat`
  puts it there), so the typed ops now take the index from the memo when their operand is that
  string. The `str_prim` and `cclass` bodies split into `_in` forms that take a text and its
  index. The `nqp::` table wraps those same forms in `with_str_index`, so there is still one
  implementation.
- **CallGen links.** A linked `CallGen` site looked its link up twice, `contains_key` then
  `get`. It now probes the map once.
- **Frame pops.** Popping a TRIR frame called `Vec<Value>::truncate` on three boxed stacks even
  when the frame had left them as it found them. It now truncates only when there is something
  to drop.

`bench-json-fast-decode` (+jit, callgrind, one workload): 1,054,128,410 → 1,016,047,161
instructions (-3.6%).
