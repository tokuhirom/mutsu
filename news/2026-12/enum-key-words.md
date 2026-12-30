# Enum keys and `cmp` in hot code

An enum key written as a bare word (`Less`, `red`) was looked up again on each
read; the word now remembers its key. `cmp`, `<=>` and `leg` on plain numbers
and strings, and `==` on enum keys, no longer keep a sub or method from being
compiled, so `if ($a cmp $b) == Less { ... }` runs several times faster.
