# Deep recursion reaches its old depth again

Running defaults and `where` clauses on the light call (#23905) made the native frame of every light call larger, also for calls that have neither. `sub f($n) { $n == 0 ?? 0 !! 1 + f($n - 1) }` could recurse about 19% less deep before "Too deep recursion", and `f(50000)` failed in a test file. The steps only some calls need are functions of their own now, and the depth is back within 3% of what it was.
