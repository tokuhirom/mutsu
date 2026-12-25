# Supplies that start anew for each tap, schedulers, and names in word quotes

- **Each tap of a Supply gets its own run.** Every consumer of a
  `Supply.interval` counts from 0, also after another one closed its tap.
  `Supply.start` runs its block on another thread for each tap of the inner
  supply, so one block that waits does not hold up the values after it.
  `migrate` works over any supply and is done when its source and the current
  inner supply are.
- **`head(*)`, `head(*-1)`, `tail(*-1)`, `skip`, `min` and `max`** work over live
  supplies, `supply` blocks and intervals.
- **`start` under a user's scheduler** cues its block with a `:catch`, and a
  class that `does Scheduler` has the role's own methods.
- **A `whenever` inside a `whenever`** starts once the block around it has run:
  its values come after the outer setup, one at a time, and the block is not
  done while the inner source is open.
- **A `react` block that ends** closes the subscriptions its sources left open.
- **Text of nested lists.** `"{…}"`, `say` and `.raku` of a list that holds a
  Channel's or a Supply's `.list` show its elements.
- **Word quotes.** `«a:!b'c-d»` and other unfinished colon pairs in `« »` are
  refused as Rakudo refuses them, and `:b'c-d` is one name.
- **Error texts.** A symbol no one declared directly after a term (`$x⟨3⟩`) is
  a "Bogus postfix", `1.0__1` is "Confused", a method declared twice with `my`
  is an `X::Redeclaration`, and a twigil-less attribute (`has $a`) read or
  written on a type object says that the type object has no attributes.
- **Attributes without a twigil** can be read in the methods of an object made
  by `self.bless`.
- **`.name` of an Array or Hash** answers the variable it was declared as, or
  `element`, and `WALK` on a built-in type object finds the type's methods.
