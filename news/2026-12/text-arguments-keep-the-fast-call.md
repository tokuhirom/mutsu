# Text arguments keep the fast call

`$s.index($needle)`, `.contains`, `.starts-with`, `.join` and the other
built-in methods that throw a `Failure` given as an argument (#24096) took the
slow call path for every string argument, since a string may be a count
(`.head("2")`). Only a method that has a count takes it now. The HTML
tokenizer of #24087 takes 41 ms again on a page it needed 56 ms for.
