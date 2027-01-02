# `@a[$i]++` in one thread is not lost while another greps `@a`

`.grep` shares the elements it finds with its result by turning them into
containers in the array. Now and then it put back the value from before an
`@a[$i]++`, `++@a[$i]` or `@a[$i]--` that another thread had just stored.
