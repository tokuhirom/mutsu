# A block's return leaves a routine called by its qualified name

A `return` inside a block of a routine called by its qualified name
(`R::a(...)`), such as `if %h{$k} -> ($a, $b) { return $a }`, did not return
from the routine: the block caught it, and the routine went on (or, called
from another sub, the return left that sub instead). The routine's frame is
now named by its own short name, so the return finds it. This fixes
Arrow::IPC's `parse-format` (#22874).
