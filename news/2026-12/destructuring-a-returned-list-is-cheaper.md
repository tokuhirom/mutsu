# `my ($a, $b) = f()` in an ordinary routine costs less

The list a call returns is now read element by element into the targets,
without an Array in between. A routine compiled on the fly also hands its own
nested subs to every call, not only to the first two, so those subs no longer
look their outer variables up by name. And a variable declared in an `if`
branch keeps its fast store when it is also incremented there.

The HTML tokenizer of #24087 takes 13% to 17% less time on four of its six
documents (`<ul>` lists: 24.8 ms to 20.7 ms).
