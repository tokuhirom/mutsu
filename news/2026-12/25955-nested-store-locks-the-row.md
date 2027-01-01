# Concurrent stores into a nested element no longer crash

Threads that stored into the same row of a shared array or hash
(`%h<k>[$i] = 1`) could, in rare cases, free its memory twice: the quick path
for such a store locked only the row, the general one only the container around
it. The general path now locks both (#25955).
