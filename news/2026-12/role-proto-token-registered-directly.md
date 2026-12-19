# Grammar roles with many tokens load and compose faster

A role body's `proto token name {*}` used to be compiled again every time the
role was composed into a class or mixed into an object, and every `token`,
`rule` and `regex` in a role body was compiled again, one statement at a
time, when the role was registered. Lingua::NumericWordForms' base role
declares 54 protos and 81 tokens and each of its 19 language roles about 40
more, so loading it ran the compiler about 800 times and every language
mix-in another 54. These declarations are now registered directly, which is
all their compiled form did; a role body's tokens also keep their source line
at registration, as they already did at composition.
