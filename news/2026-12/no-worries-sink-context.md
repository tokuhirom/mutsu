# `no worries` drops the "Useless use ... in sink context" worries

`no worries` switched off only some compile-time worries. The sink worries of
its scope are dropped as well now (#24016): the state the pragma has at the end
of a block counts for the whole block, and an inner `use worries` brings them
back. `use fatal` still turns them into errors.

The worry for a statement with a modifier (`$s + 1 while f()`) names the
expression alone and points at it.
