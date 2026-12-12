# A Nil stored into a native array element is refused

An element of a native array (`my int @a`, `my num @a`, `my str @a`, and every
sized width) is not a `Scalar` container, so it has no default for a `Nil` to
restore. mutsu used to decay such a `Nil` to the native zero, the default a
*read* of a missing element answers, so `my int @d = 1, 2; @d[0] = Nil` left
`[0 2]`. It now raises what rakudo raises (#21189):

- `@d[0] = Nil`, `@d.ASSIGN-POS(0, Nil)`: `X::TypeCheck`, "Type check failed in
  assignment to int array element #0; expected int but got Nil (Nil)";
- `@d.push(Nil)` / `@d.unshift(Nil)`: "Type check failed in push to int array";
- `@d = 1, Nil`, `my int @d = 1, Nil`, `@d.STORE((1, Nil))`: "Cannot unbox a
  type object (Nil) to an int.";
- `@d.append(Nil)` / `@d.prepend(Nil)`: "Cannot unbox a type object (Nil) to int."

The refused store leaves the array unchanged. A read of a missing element is
still the zero (`my int @r; @r[4]` is `0`), and so is a slice store
(`@z[0, 1] = Nil, 5`), as on rakudo.

The decision has one home: `ArrayData::checked_nil_store` and
`Interpreter::assign_store_nil_default` answer a `NativeNilStore` refusal
instead of the zero, and each writer turns it into its operation's wording
(`NativeNilStore::into_error`).
