# A parametric role whose body reads its parameters composes at parse time

`role R[$x] { @log.push($x) }; class A does R[1] { }` kept the class's compose
for the run: the parse-time run of the role body refused `$x`, which is not a
unit variable, and every later `BEGIN` of the unit was held in the prologue
behind it. The class's compose now binds the role's parameters to its
arguments ahead of the body (a plain positional scalar each, typed or not),
as the run-time concretization does, and runs it at the class's closing `}`,
as rakudo does (#20911 slice 2). A role with a defaulted, named, slurpy or
non-scalar parameter keeps the run-time compose.
