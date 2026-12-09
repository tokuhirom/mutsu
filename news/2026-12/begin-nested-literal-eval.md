# A nested BEGIN runs a literal EVAL of its scope's routines at parse time

A `BEGIN` nested in a routine or a block whose literal `EVAL` text names only routines now runs
when the parser reaches it, as on rakudo (#20166, ADR-20414 A2). The routines can be plain `sub`s
or `multi` families of the scopes around it. The loader installs them for the run, where the
`EVAL` finds them, and takes them out again after it.

```raku
my $r;
sub f { sub helper { 'eval' }; BEGIN $r = EVAL 'helper()' }
say $r;   # eval
```

If the `EVAL` text names a variable of those scopes, read or assigned, the `BEGIN` still keeps its
place in the BEGIN-time prologue. The `EVAL` is not yet compiled against the scopes' parse-time
copies.

The closedness scan of an `EVAL`'s text also skipped the variable of an assignment
(`EVAL q[$x = 5]`), a `temp`/`let` or a read-only mark, so such a variable was never reached. A
nested `BEGIN` with such an `EVAL` then ran without the variable and died with "Variable '$x' is
not declared". The scan now counts that variable. A top-level `BEGIN $c = EVAL q[$x = 5]` still
leaves `(Any)` in `$c`, filed as #20797.

In `t/control/begin-prologue-inner-calls.t`, 26 nested BEGINs are now kept, down from 27.
