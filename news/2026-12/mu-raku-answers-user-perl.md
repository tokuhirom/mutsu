# `.raku` answers a user `perl`

Rakudo still honours a `perl` method written before `raku` existed: its
`Mu.raku` calls a user-declared `perl`. So a class (or a composed role, or a
type built through the MOP with `.^add_method`) that declares only `perl`
renders through it under `.raku`, under the default `.gist` of an instance, and
wherever it appears inside another value's rendering: an array element, a Pair
value, a nested attribute. mutsu rendered the default `Class.new(...)` text in
all of those places.

The default instance renderer now hands a `raku`/`gist` of an object with a
user `perl` in reach to that `perl`, and a type object's `.raku` is resolved
to the user `perl` at the call entry, where `.perl` was already resolved to
`.raku`. A user `raku` stays more specific and still wins.

ADT relies on this: it adds `perl` and `gist` to its container class through
the MOP and expects nested constructors to render through them
(`Tree.new-branch(left => Tree.new-leaf(...), ...)`).
