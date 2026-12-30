# A `MAIN` inside a `unit module` is not called

The program calls the `MAIN` of its outermost scope when the mainline is done.
One declared or imported behind `unit module NS;` (or `unit package`) belongs to
that package, and Rakudo does not call it. mutsu did, so the test file of
Getopt::Subcommands, which imports a `MAIN` and calls `RUN-MAIN` itself, ended
with the module's "No command given" and exit code 2 (#25538).
