# Threads that share a lazy list no longer lose or repeat elements

Several threads can now iterate one lazy array (`my @a = (1..Inf).map(...)`,
`lazy gather { ... }`, `1, * + 1 ... *`) at the same time. Before, two threads
could both start to produce the same element, or one could see the list empty
while the other ran the `gather` body, so loops ended early, elements came
twice, and some programs never finished (#25710).

One thread at a time now produces the elements of a list; the others wait for
it and then read what it made. If the block of a `.map` or `.grep` is itself
blocked for more than two seconds (it wants a lock that a waiting thread
holds), a waiting thread goes on without it, and the element that is ready
first counts. Two threads that wait for each other's lists get an error instead
of a hang.
