# A parse-time BEGIN may declare a group with code elements

`BEGIN my (&plan, &ok) = do { use Test; (&plan, &ok) }` is how roast's
`S32-list/skip.t` imports `Test`'s routines into a block-scoped name. Such a
group declaration waited for the BEGIN-time prologue, and so did every
compile-time effect after it (#20166).

It now runs at parse time:

- While the `BEGIN` runs, each code element is assigned under a scalar alias,
  and so is every read of it in the group's value. The fragment otherwise
  compiles a store to an undeclared `&x` as read-only.
- The replay declares the element as `&x` with the routine it was left with.

Two fixes made this possible: a routine a parse-time `BEGIN` leaves is
carried through the RakuAST conversion (#20313), and a `use` in the `BEGIN`'s
`do` block no longer imports into the whole unit (#20312).
