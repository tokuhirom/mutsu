# Values of the core types answer the methods of `Any` and `Mu` as in rakudo

A comparison of about 110 common methods on 67 kinds of value found these
differences, now gone:

- `.isa(Any)` and `.isa(Mu)` were False for many core types (`Lock`,
  `Signature`, exceptions, `$*KERNEL`): the parents of a core class stopped
  before `Any`.
- `$promise.ACCEPTS($promise)` and the same call on a `Channel`, an
  `IO::Handle`, a `Parameter` or an `Attribute` died; `$exception[0]:exists`
  was False.
- A value with a role mixed in lost it in `.self`, `.item`, `.head`, `.max`,
  `.sort` and the like.
- `any(1, 2).grep(&f).elems` was `any(0, 0)`, and `any(1, 2).take` took each
  value instead of the junction.
- `+$exception` reads the message as a number.
- `Slip.deepmap` and `.duckmap` answer a `Slip`; `.^shortname` of a value of a
  `my enum` is the enum's name; `.^roles` knows the roles of `Duration`,
  `SetHash`, `Supply` and others.
