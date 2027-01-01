# Storing into a nested element while another thread changes the row

`%h<k>[$i] = ...` in one thread and `%h<k>.shift`, `.push`, `.splice` or
`%h<k><j>.pop` in another could end the process with "Invalid deallocation" or
a segmentation fault. The store now holds the lock of every row it looks into,
at any depth.
