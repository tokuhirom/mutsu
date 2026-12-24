# Reading an array element while other threads resize the array

A block that ends in an element read (`{ @x[3] }`) looked at the live array
without its lock, and could fail with "range start index … out of range" while
another thread pushed or shifted.
