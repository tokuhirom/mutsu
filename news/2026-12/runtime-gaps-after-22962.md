# Three run-time gaps left after the #22962 parse fixes

Three forms that parse since #22962 now run as on rakudo (#22971):

- `%h{} = 1` dies with "Odd number of elements found where hash initializer
  expected", as `%h = 1` does. A hash's zen slice, a hash held in a scalar
  (`$h{} = 1`) and a raw routine returning the hash (`f(%h) = 1`) all refuse
  an initializer with a dangling key. Before, they stored `{1 => (Any)}`.
- `given 1 -> { }` dies with "Too many positionals passed; expected 0
  arguments but got 1": a pointy block with an empty signature takes no topic.
- A statement modifier opens no scope, so `my enum E <a b> if 1; say a` and
  `my \x = 5 if 1; say x` see the declared terms. The compile-time
  undeclared-routine check had treated the modifier's body as a nested scope.
