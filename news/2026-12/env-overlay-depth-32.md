# Deep call chains flatten their environment half as often

A call's environment is chained over its caller's, and once the chain reached 16 tiers
each new call flattened the chain into one tier (about 80k instructions in a
combinator parser). Code that keeps its call chain between 16 and 32 deep, such as a
FunctionalParsers grammar or a recursive XML walk, paid that on nearly every closure
call. The limit is now 32 tiers. FunctionalParsers' parse loop runs 2.7% fewer
instructions and Audio::Hydrogen's song test 1.5% to 3% fewer (#22212).
