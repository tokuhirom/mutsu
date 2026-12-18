# Chained `.grep` / `.map` callbacks compile to native kernels

A closed integer callback such as `* %% 3` or `* + 1` runs as a native kernel once its loops have
seen 256 elements (ADR-19288, `vm_map_kernel`). The count came from the loop's held list. A
`.grep` or `.map` chained after another is pulled a chunk at a time over a feed, whose held list
starts empty, so its count stayed at zero and the callback never compiled: in
`(1 .. 200_000).grep(* %% 3).map(* + 1).sum` neither callback ran natively, while each one alone
did. A fed loop now counts the elements its pull asked for.
