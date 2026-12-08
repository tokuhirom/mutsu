# An attribute's type-object default is checked at declaration

`has Int:D $.a = Int` and `has Int $.a = Str` can never hold their default,
and rakudo reports `X::TypeCheck::Attribute::Default` when the class is
declared. mutsu only checked literal defaults there, so the type-object case
surfaced later as an `X::TypeCheck::Assignment` from `.new`, or not at all. A
default that is a bare type name (other than `Mu`, which rakudo leaves to
construction) is now checked with the literal ones. Exposed by the roast
refresh that dropped the rakudo TODOs on `S12-attributes/smiley.t`.
