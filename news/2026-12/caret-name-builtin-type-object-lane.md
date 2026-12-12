# `.^name` on a built-in type object skips the by-name dispatcher

`.^name` on a built-in type object reached through an expression (`42.WHAT.^name`,
`@a.of.^name`) used to fall through every lane to the compiled-method tail's by-name dispatcher,
which made it the most widespread method at the busiest `src/vm` slow-path site (1,023 test
files). The caret-name lane, which already answered plain values and ordinary user classes, now
also takes a type object whose name is a built-in type, with the same guards: a user
`method ^name` or a metamodel class still takes the general route, and roles, subsets, enums and
parameterized types keep it too. Over the files that reached that site, those still reaching it
for `^name` fell from 1,023 to 756. A 20,000-iteration `42.WHAT.^name` loop went from 656M to
139M instructions, about 26k fewer per call. Part of #20195.
