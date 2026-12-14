# `~~ Signature` still binds the parameters before a capture

A signature with a capture parameter (`|`, `|c`) matched every argument,
because `Signature.ACCEPTS` returned True as soon as it saw that the
signature had a capture. Now the parameters before the capture have to bind
first: `%(A => 1) ~~ :(:$A!, :$B!, |)` is False, as in rakudo. ProblemSolver
selects the constraints to run this way. It used to run a two-variable
constraint with one variable bound and died with "Required named parameter
'A' not passed".
