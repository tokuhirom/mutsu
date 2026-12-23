# Roles composed together are checked against each other

`5 but (A, B)`, `$obj does (A, B)`, `.^mixin(A, B)` and `class C does A does B`
each make one type out of a set of roles. rakudo refuses the set when its
members clash; mutsu only noticed a plain method in a class header and
otherwise let the later role win silently (#23160). Now, as in rakudo:

- a method (submethods and private methods included) two members implement is
  `X::Role::Unresolved::Method`, also for one role with two arguments
  (`(R[1], R[2])`) and for a role that composes both;
- a multi candidate two members declare with one signature is
  `X::Role::Unresolved::Multi`;
- an `only` method beside a `multi` of the same name is an error;
- an attribute two members declare is `X::Role::Attribute::Conflicts`.

A stub in one member may be implemented by another (`but (Stub, Impl)`), and an
unimplemented one names the mixin type (`Int+{A}`).

Values in such a list are members too: `5 but (A, "x")` is one application
(`Int+{A,<anon|1>}`), and `does ("x", 3)` mixes both in. A list that is not
written out in parentheses (`but @roles`, `but <a b>`) is a value and mixes in
an `Array`/`List` method instead of composing its elements.
