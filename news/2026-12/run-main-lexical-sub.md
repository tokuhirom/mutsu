# `RUN-MAIN` calls the routine it is given

A `my sub MAIN` declared in a routine or a block, and an anonymous sub, can be
handed to `RUN-MAIN`. It looked the routine up by name and found none, so the
program printed "No usage information could be determined".
