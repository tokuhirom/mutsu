# Omitted `@a = [1, 2]` and `%h = {}` parameters are cheap

A call of a sub with a default on an `@` or `%` parameter went through the slow argument binder,
whether or not the argument was given. It now takes the same path as a call without defaults. A
default that is an itemized Hash (`%h = ${a => 1}`) loses its item container, as in Rakudo.
