# A role's type parameter as a hash key type

- `role R[::T] { has %.h{T} }` and `my %h{T}` in a role's method or after a `::T` capture use the type the parameter stands for; the key type stayed `T` and refused every key.
- `has T() $.x` in a role converts into that type.
