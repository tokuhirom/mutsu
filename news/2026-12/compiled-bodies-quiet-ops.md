# Compiled bodies run their simple steps faster

A closure or routine that has been compiled for the values it is called with
now runs its simplest steps (loading an argument or a captured variable,
reading an element of a list, integer arithmetic) in one tight loop.
