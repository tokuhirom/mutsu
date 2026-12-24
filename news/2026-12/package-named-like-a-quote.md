# A package may be named like a quote language

After `package Q {}` or `module q {}`, `(Q, 1, 2)` still started a quote and
failed to compile. The name is now a term once it is declared, also inside the
package itself and when only `class Q::R {}` is declared, as it already was for
`class Q {}` (#23495).
