# A loop topic handed to an lvalue call stays the element

`for $m<list> { f($ptr, $_) = $v }` passed the callee the whole list instead of
the current element, and wrote that list back into the caller's `$_`. The loop
stages its subscript source in a scalar and names it as the topic's source; the
writable-`given` path that shares a topic's source container when `$_` is
captured as an argument boxed that staging scalar. It now shares the source
only while the source still holds the topic itself. TOML::Thumb's grammar,
whose `walk-key` is called exactly this way for every `[table]` header, parses
again (176/194 of `t/valid.t`, as on rakudo).

A `:=` bind to a hash element keyed by an itemized Array (`my $a = ['b'];
my $r := %h{$a}`) also binds the element container now instead of taking the
slice path.
