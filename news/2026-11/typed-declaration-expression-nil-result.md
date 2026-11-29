# Typed declaration expressions return the stored Nil-reset value

An expression-form typed scalar declaration now registers its type before storing a computed initializer. When that initializer returns `Nil`, the store resets the scalar to its declared type object, and the declaration expression yields that same object. A declaration with `is default(...)` likewise yields its applied default after a computed `Nil` initializer.
