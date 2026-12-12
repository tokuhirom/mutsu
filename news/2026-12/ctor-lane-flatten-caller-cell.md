# A collapsed frame no longer adopts a caller's same-named cell

A constructor lane (`Foo.new` for a class with a typed attribute) collapses
the running frame's scoped env into one flat map, and that map also holds the
callers' names. The `GetLocal` cell-adoption probe treated every container in
it as the frame's own, so a method's `my $xml` could take a caller's `:$xml`
cell. A debug build asserted on the read (the ADR-0097 §15 env/slot
invariant). The probe now consults the collapsed frame's write log: only a
name the frame wrote itself is its own.

DOM::Tiny's grammar action method hit this through `DOM::Tiny::HTML::_parse`.
A second path, where the action method's frame starts with its caller's names
already in its own tier, remains open in #20424 (#20424).
