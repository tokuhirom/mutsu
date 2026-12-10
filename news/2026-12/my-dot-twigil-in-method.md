# `my $.x` inside a method declares a lexical and an accessor

A `my $.name` declaration inside a method body used to be read as a second
attribute declaration, so a class that also had `has $.name` died with
`X::Comp::Trait::Duplicate`, and without one the value was evaluated once at
class-declaration time. Like rakudo, mutsu now reads it as a lexical plus a
generated `name` accessor method in the enclosing class that returns the
lexical (and is `rw`). The accessor wins over the attribute's own accessor,
`$!name` still reads the attribute, and the accessor closes over the latest
run of the method. The RakuAST view renders the declaration as written.

This unblocks loading Parser::FreeXL::Native (#20845).

When the declaration is the last statement of a method, the method returns
the initialized lexical's value (#20790).
