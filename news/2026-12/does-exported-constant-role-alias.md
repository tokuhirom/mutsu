# `does C` through an exported constant alias is not a pun

When a module exports `our constant WC = K::WC` (a role) and also mentions `WC`
in its own code, a class header `does WC` reached composition with the parent
already resolved to `K::WC` while the `does` list still said `WC`. The check that
tells `does` from `is` missed the match and took the role for an `is WC` pun,
composing the role's pun class, whose `method wv { ... }` stub then failed:
"Method 'wv' must be implemented by K::WC". A `does` name is now also matched
through the constant it binds (Wheel's `WheelConvertible`, #21442).
