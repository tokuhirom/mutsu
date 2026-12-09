# A loop's LAST phaser sees the last iteration's `my` variables

Rakudo runs a loop's `LAST` phaser in the last iteration's lexical scope. A
`my $value` declared in the loop body is therefore that iteration's variable
inside `LAST`. mutsu lowers the phaser to code after the loop. Only `state`
variables were carried across, so `LAST { return $value }` read an *outer*
`$value` of the same name, or an undefined value if there was none.

The body's top-level `my` declarations are now captured each iteration, just
as `state` ones were, and are rebound for the phaser. Alma's
`Q::StatementList.run` returns its last statement's value this way, so a
function that ends without `return` (`func f(n) { n == 2 }`) now returns that
value. Before, it returned whatever an unrelated `$value` held, which was a
module-level loop variable in Alma's builtins.
