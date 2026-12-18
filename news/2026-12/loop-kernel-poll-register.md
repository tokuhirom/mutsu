# Loop kernels count down to their next poll in a register

A native loop kernel used to load, decrement and store its poll countdown
in memory on every iteration, and reload the range's end and inclusiveness
too. The store-to-load dependency through memory set the pace of tight
loops. The countdown now lives in a register for the run and the bounds are
read once: the rakupp suite's `loopsum` drops from 27 to 23 instructions per
iteration and runs about 1.5 ms faster, and other kernel loops gain alike.
