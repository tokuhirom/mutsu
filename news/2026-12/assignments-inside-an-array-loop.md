# Assigning other arrays inside `for @a` no longer slows the loop down

While a `for` loop ran over an array, every `@other = ...` in its body kept the
old contents of `@other` until the loop ended, and the loop searched all of them
on each iteration. Only an assignment to the array being looped over does so now.
