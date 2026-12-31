# The keys of a `my enum` end with their block

After a loop in a routine or closure, or after an `if` beside an enum without a name, a key of a `my enum` declared in the body stayed visible and hid the sub or key of the same name. The earlier meaning is now back when the body ends. `EVAL 'yy'` also reads an enum key before a sub of that name, as code outside `EVAL` does (#25780).

A closure in the block of a `.map` that reads such a key before the enum is
declared reads the enum's value, also where a scope around has a key of the name.
