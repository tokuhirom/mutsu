# A method body's container-less scalars are values, as a sub's are

ADR-19693 D2 decides at compile time that a scalar with no container of its own is passed to a
call as a value: a readonly `if`/`with` pointy parameter (#20922), `my $x := 5`, or a readonly
alias of one. An `is rw` parameter then refuses it with `X::Parameter::RW`, and no by-name
writeback is queued. The verdict holds only while nothing in the body rebinds the name, which a
whole-body scan (`rebound_scalars`) answers.

A method body never ran that scan. Its compiler is a fresh one that does not inherit the
enclosing unit's state (by design), and the scan result stayed at its default, "unknown". So no
scalar of a method body was ever readonly: `method m($v) { if $v -> $t { r($t) } }` let an
`is rw` `r` write into `$t`, and through a proto with a body an `is rw` multi candidate matched.

The method compiler now scans the method's own body. That is sound for what it is asked: the
method compiler sees no enclosing scope's verdicts, so it only asks about the method's own
declarations, and only the method body and the closures in it can rebind those.

This is the case the RakuAST deparser hits (`if $ast.name -> $astname { self.deparse($astname) }`
through `proto method deparse(|)`), so its by-name writeback drains are gone from #19693's
drain narrowing.
