# Types declared inside an expression, and errors rakudo reports before the run

A class, grammar or subset declared inside an expression is now known behind
it: `my $r = class Q { }; if Q { }` and `$x ~~ S` were taken for a quote or a
substitution. `subset S` is a term without `of` or `where` too.

These programs are refused before they run, with rakudo's error: a trait's
argument that breaks off (`class A is foo(1 +) { }`), a dynamic variable in a
package (`$*A::B`), a number behind a method's name (`"a".substr :1`), and
`A::B * 1` when nothing declares `A::B`.
