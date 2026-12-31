# Closures that refer to each other are freed in more cases

A variable that holds a closure which names that same variable is a cycle, and
only the cycle collector can free it. It missed two shapes, which stayed in
memory until the program ended: a closure made inside another closure, and the
closures of a routine with 32 or more names in scope (nested subs count
several). A program that builds such objects again and again, as
Terminal::ANSIParser does for each parser, no longer grows with each one.
