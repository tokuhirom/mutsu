# Reading `Pkg::<$x>` is about four times cheaper

When a package held the key, a `Pkg::<$x>` read still built a one-entry
`Stash` object and dispatched `AT-KEY` on it as a method. It now returns the
entry directly. A loop of 5000 `P::<$p>` reads drops from 360M to 86M
instructions, and its allocations from 263K to 27K. A missing key and the
pseudo-packages (`MY::`, `OUTER::`, `CALLER::`, `DYNAMIC::`) take the same
path as before.
