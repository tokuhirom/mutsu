# A parametric role's `^mixin` keeps the role's parents

`Class.^mixin(R[Int])`, where `role R[::T] is Hash`, now builds the mixin
class `Class+{R[Int]}` for every base class, not only for Array-like ones.
Before, the mixin type object dropped the role's `is Hash` parent, and so did
the instances its `.new` built. `.new` on such a type object now constructs
that class.

Related fixes found along the way:

- A registered mixin class (`Class.^mixin(R)`, `Class but R`) is listed once
  at the head of its `.^mro`. It used to appear twice.
- A parameterized builtin parent (`is Hash[Int, Str]`) contributes its whole
  chain (`Hash, Map, Cool, Any, Mu`) to the MRO.
- A subclass of a parameterized Hash (`class W is Hash[Int, E]`) is an object
  hash: its storage is built by `Hash[Int, E]`'s constructor, an enum key
  reads back through `$w{A}`, and `.of` / `.keyof` answer from the
  parameterized parent (a bare `is Hash` gives `Mu` and `Str(Any)`).
- `.^set_name` on a mixin type object also renames the class, so its
  instances' `.WHAT` shows the new name.

Net::Telnet's `t/04-pending.t` now passes (#20753).
