# A statement control can name a routine in a call

An argument like `default` in `insert('table', default)` can refer to an
imported routine. Only grouping parentheses start a new statement there.
Statement modifiers such as `if` still require whitespace (#25364).
