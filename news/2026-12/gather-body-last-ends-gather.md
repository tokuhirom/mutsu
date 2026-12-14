# A `last` in a gather body ends the gather

An unlabeled `last` that leaves a `gather` body used to escape the gather and
leave whatever loop surrounded it: `for 1..3 { @a.push: (gather { take 1; last }).elems }`
left `@a` empty (rakudo: `[1 1 1]`). The gather is now the handler for that
`last`, in both the lazy pull and the eager force: the gather ends with the
elements it took so far and the surrounding loop carries on (#22015).
