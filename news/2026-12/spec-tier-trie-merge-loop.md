# A trie merge's loop runs in its compiled method body

The specializing tier (ADR-22739) now compiles the loop of a frequency
trie's merge (ML::TriesWithFrequencies, Anton's Trie-creation benchmark)
instead of handing it to the frame:

- `$r.children{$k} = $v`: the element store through a generated accessor,
  with the element type checked, uses the general path's own lane.
- A method of no or one positional argument on a built-in Hash or Array
  (`$s.children.keys`, `$r.children.push: $pair`) runs the frame's own
  call-site handler, so every dispatch layer answers as on the frame.
- `$s.children{$k}:p` (and `:k`, `:v`, `:kv`) on a Hash, and
  `$s.children{$k}` passed to a method, read the element as the frame
  does, also when a typed Hash keeps it in its own container.
- `{$k}:exists` answers for an element in its own container.

Test: `t/oo/attribute/method-spec-tier-accessor-elem-store.t`.
