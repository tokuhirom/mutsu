# `temp` on a module's lexical is restored when an exported sub returns

`temp $x` on a module's file-scope `my $x`, inside a sub the module exports
(or an `our sub` of an in-file `module`), now restores the variable when the
sub returns. The variable lives in the module's store, not in the sub's
frame: the sub reads and writes it there, but the save read a stale copy and
the restore wrote back by name into the frame, so every call started from
the value the previous one left.

The save now binds the name to the store's cell for an in-file module's
lexical, and the restore writes a loaded compunit's file-scope lexical back
into the unit-lexical store. Typesafe::XHTML::Writer, whose tag subs all
start with `(temp $indent) += 2`, now passes all four of its test files, as
on rakudo (#20696).
