# `::($name)` no longer slows down the method calls after it

Looking a type up by a computed name (`::('Monad::Maybe')`) first registers the
subs that module loading left for their first use. It announced a change to the
program's types even when there was nothing to register, so everything mutsu
had remembered about method calls was thrown away at each lookup. Now that
happens only when something is registered.

Monad's combinators, which look their result types up this way, take 41% fewer
instructions, and a program that runs them in eight threads finishes in 1.2 s
instead of 2.1 s.
