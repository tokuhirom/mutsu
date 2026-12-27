# Concurrent `%h<k>[$i] = v` stores no longer crash or hang

Threads that stored through `%h<k>[$i]` or `@a[0][$i]` of one shared container
could crash, spin for ever or report `Arc counter overflow`, about once in four
runs of a hot program. Several read-only looks that the store takes before it
writes walked the container while another thread resized it. They now hold the
lock of the container's root, as the store itself does (#25070).
