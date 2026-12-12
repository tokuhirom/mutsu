# `trait_mod:<handles>` can be called on an attribute built through the MOP

A meta-programming module that builds its classes with `Metamodel::ClassHOW`
creates each attribute with `Attribute.new(...)`, adds it with
`.^add_attribute`, and then applies traits by calling them as subs, the way the
declarator would. ADT does this for the attribute that holds each constructor:
`trait_mod:<handles>($attr, -> { %handlers{$name} })`. mutsu died with
`Unknown function: trait_mod:<handles>`.

CORE's `trait_mod:<handles>(Attribute:D $target, $thunk)` candidate now
exists. It calls the thunk and reads its value the way rakudo's handles
applier does: a string names a method, a `Pair` renames one, a type object
forwards that type's methods, a regex forwards the names it matches, `*`
forwards every unknown method, and a Positional (itemized too) contributes each
of its elements. The result goes through the same resolver a `handles` on a
`has` line uses, onto the attribute's package. User `trait_mod:<handles>`
candidates are still tried first.

ADT's `t/02-EXPORT.t`, `t/03-positional.t` and `t/04-whitespace.t` now pass;
`t/01-tree.t` is down to the nested rendering gap filed as #21305.
