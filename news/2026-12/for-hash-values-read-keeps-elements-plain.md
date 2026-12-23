# A loop that only reads `%h.values` leaves the hash's elements alone again

`for %h.values { $sum += $_ }` promoted every value of `%h` to a shared
container cell before the first iteration. The compiler already asks for the
plain values in such a loop, but since #22794 a by-value `.values` call on any
Hash hands out the element containers, as `for $obj.h.values { $_++ }` needs.
The compiler now says so explicitly when the loop only reads, and a Hash then
answers with its values (#22888). Loops that write the topic still write
through to the hash.
