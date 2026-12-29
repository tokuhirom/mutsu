# `:=` to a typed array or hash attribute checks the type

- `has Int @.a` refuses `@!a := [1, 2]` with `X::TypeCheck::Binding`, as
  rakudo does and as `my Int @a := [1, 2]` already did. The untyped array was
  accepted and given the declared type.
- `has %.a{Int}; %!a := %h` binds the hash itself; the attribute got a copy.
- `$!a := v` for a parameter `\v` that received a `my Int @z` no longer dies
  with "Type check failed in assignment to $\v".
