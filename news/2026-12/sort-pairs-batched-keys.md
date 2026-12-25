# `.sort(-*.value)` over Pairs computes its keys in one pass

Sorting a list with a one-argument block computes all keys as one `.map`.
A list with a `Pair` in it was left out and paid a full closure call per
element. It now takes the same path (#23860).
