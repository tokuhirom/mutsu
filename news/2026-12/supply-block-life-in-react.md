# A `react` follows a `supply` block to its real end

A `supply` block read by a `react` ended too early when one of its `whenever`s
opened another, or never when it read another `supply` block. Values got lost,
`LAST` ran before them, a `die` missed the reader's `QUIT`, and some programs
hung (#24991):

    my $i = supply { whenever Promise.in(0.1) { die "z" } };
    my $m = supply { whenever $i { emit $_ } };
    react { whenever $m { .say; QUIT { default { say "quit: $_" } } } }

What a block has left running, and which phasers its end runs, is now decided in
one place (`src/vm/vm_react_blocks.rs`). `next` and `last` in the `whenever` that
reads a `supply` block no longer reach the body that emits, and a reader that
dies no longer runs its own `QUIT`.
