# Threads that compete for an atomic variable no longer slow each other down as much

Four threads that ran the same `loop { ... last if cas(...) }` took more than
twice as long as one thread doing all the work, because every start of the
inner loop took locks they shared. A loop now starts without one. `cas` and
`⚛++` with integers on an attribute, and `cas` on an array element, also do
less work of their own.
