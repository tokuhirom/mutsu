# Small methods that pass their parameters on run in the light method frame

A small method body that passes one of its parameters to another method (`self.helper($x)`),
calls a private method (`self!helper($x, 2)`) or returns a parameter used to keep the method in
mutsu's heavier frame. These bodies now run in the slot frame, which marks the passed
parameters readonly so an `is rw` callee still refuses them. A call like
`method m($a) { self.id($a) }` costs about a quarter less (about 18,300 to 14,000
instructions, the callee included). Part of #18267 (ADR-22636).
