# Methods with `@a = [...]` or `%h = {}` parameters are called faster

A default on a positional array or hash parameter sent every call of the
method through the slowest argument binding, even when the argument was
given. Both kinds of call now use the ordinary fast one, as subs do. An
itemized default (`%h = ${a => 1}`) loses its item container, as in Rakudo.
