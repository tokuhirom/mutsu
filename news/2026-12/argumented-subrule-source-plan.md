Argumented subrule calls in regex source trees now lower directly to named-call
execution atoms. This lets eligible grammar rules use their parser-produced
source tree as the execution plan instead of parsing the same rule body again
at its first match. Literal `<at(N)>` assertions retain their position-specific
behavior.
