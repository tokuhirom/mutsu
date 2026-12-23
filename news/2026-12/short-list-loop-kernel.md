# A `for` over a short list runs as a loop kernel too

A `for` whose body can be compiled ran natively only over a list of 16 items or
more. Setting up a compiled loop costs no more than setting up the general one,
so a loop entered at least 16 times now runs natively over a list of any length.
