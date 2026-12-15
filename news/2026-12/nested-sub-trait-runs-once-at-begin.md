# A nested routine's trait runs once, at compile time

A user `trait_mod:<is>` on a `sub` declared inside a block or another
routine now runs once, before the mainline, as rakudo applies it while
compiling the declaration. It used to run each time the block was entered,
and only then, so a registry the trait fills was empty for code that ran
first (Test::Fuzz's `is fuzzed`, #22290). Each entry still gets a routine that
closes over that frame, with any role the trait mixed in.

A trait that wraps the routine, and a trait on an anonymous `sub`, still run
at run time.
So does a trait that rebinds the routine's body, such as NativeCall's
`is native`: each entry runs it for its own routine.
