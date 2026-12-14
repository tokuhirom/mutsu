# Three fixes found through ScaleVec

- A qualified bareword `Pkg::Name` names the type even when `Pkg` also has
  an `our sub Name`. Result's `Result::Ok.new` inside its own `our sub Ok`
  had called the sub again and died with "Too few positionals".
- `is-approx` autothreads over a Junction argument, as its `Numeric`
  parameters ask, and runs one test per eigenstate.
- A key slice `$h<a b>:exists` answers one Bool per key even when the first
  key holds a hash, instead of reading the slice as a `%h{a;b}` path (#22277).
