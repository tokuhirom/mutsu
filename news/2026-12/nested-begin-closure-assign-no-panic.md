# A nested BEGIN whose closure assigns a block variable no longer panics

`{ my $w; BEGIN my $c = { $w = 1 } }` aborted the process with
"Expr::Ast reached the compiler". Before taking a nested `BEGIN` at parse
time, the loader checks whether a closure it makes captures a parse-time copy
of a block variable. That check compiled each closure on its own from the
parser's tree, which still holds RakuAST nodes only the lowering resolves. It
now reads the lowered fragment the run compiles (#21117). The closure's view
of the variable is still the run-time one; capturing the block's BEGIN-time
pad, as rakudo does, is #20690.
