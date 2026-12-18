# Method calls skip two lookups when entering the frame

Entering a method in mutsu's light method frame (the frame most planned method calls take)
did two kinds of name lookups that could never matter:

- A `my` variable that the body declares before anything reads it was first filled from the
  caller's environment by name. That walked the whole environment chain, usually without
  finding anything, and the declaration then reset the variable anyway. The frame now starts
  such a variable as `Nil`.
- A method has an implicit `*%_`, so the bound values did not line up one-to-one with the
  parameters. The decision whether a parameter also needed an environment entry then fell
  back to string comparisons over the parameter and local names. That decision is now found
  by parameter symbol, from the same memoized per-method table the common case uses.

On the Grid-graph application benchmark (40×40), these two changes save about 0.7% of the
instructions. Part of #18267.
