# A topic over `//`, `||`, `&&` or `?? !!` aliases the chosen operand

rakudo's `//`, `||`, `&&`, `and`, `or` and `?? !!` return the operand they
chose, container and all. So `given $a // 2 { $_ = 5 }` writes `$a`, and the
same holds for `with` and `for`. mutsu bound the value: `given` and `for`
refused the assignment, and `with` wrote a copy.

A `given` topic of that shape is now compiled branch by branch. A branch that
leaves a scalar variable (or the variable a declaration or an assignment
yields) tags it as the topic's source. Any other branch clears the tag, with
the new `ClearContainerRefTag` op. The topic is then writable exactly when the
chosen operand was a variable; when a value won, as in `given $j // 2`, it is
a read-only value, as in rakudo. `for` compiles its single item the same way.
`with` topicalizes the choice itself when its operands are only variables and
literals, since reading those again is unobservable (#20102).
