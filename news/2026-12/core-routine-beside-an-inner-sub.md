# A sub in another scope no longer changes a core routine of its name

After a scope that declared its own `sub reduce`, `sub first`, `sub max` and so
on, a call of the core routine outside of that scope went wrong:
`{ sub first($a, $b) { } }; first(&defined, 1, 2)` answered `Nil`, `max(@a)` the
whole array, and `reduce(&[+], 1, 2, 3)` died with "No such method 'CALL-ME'".
These calls now read their arguments as they do in a program without such a sub.
