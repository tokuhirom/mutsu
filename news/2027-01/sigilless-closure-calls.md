# Closures with a `\x` parameter are called faster

A call of `-> \x { ... }` whose body hands the parameter on, stores into it or
answers it no longer goes through the general call path. `@a.map(-> \x { f(x) })`
and a direct call of such a closure both gain.
