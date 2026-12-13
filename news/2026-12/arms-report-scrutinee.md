# The arms report counts only arms matched against a method name

`scripts/method-rows-report.py --arms` counted any quoted-name arm that shares
a name with a built-in method, so named-argument keys (`:ss`, `:squash`), type
names (`Set | SetHash`) and adverbs inflated ADR-21132 D6 condition 1 to 98
arms. It now counts an arm only when its enclosing `match` / `matches!` tests a
method name. That leaves 7: the pseudo-methods `VAR`/`WHAT`/`HOW`/`WHO`/`WHY`
in `methods_dispatch_match.rs`, and the `Setty`/`Baggy` coercions in
`methods_type_coerce.rs`. `--list-all` also prints the look-alike arms along
with what each one is matched against.

Part of #21132.
