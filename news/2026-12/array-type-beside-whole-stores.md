# The element type of an array stays readable while a thread stores a whole array

- A store of a whole array or hash (`@a = 1, 2, 3`, `@a>>.=succ`) freed the text of the container's type name and stored an equal one. A `push` of another thread that was reading the name for its type check could then read freed memory, and died with `Type check failed for an element of @a; expected @at but got Int`. The store leaves the name in place now.
