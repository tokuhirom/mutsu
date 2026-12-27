# Concurrent `%h<k><l>[$i] = v` stores keep every write

Threads that stored through three or more subscripts of one shared container
lost most of their writes and could crash. Each step of such a store now holds
the lock of the container's root, as a store through two subscripts does
(#25077).
