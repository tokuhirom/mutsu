# An END phaser that dies no longer skips the others or changes the exit status

An exception thrown in an `END` block used to end the program with status 1
on the spot, so the END blocks still to run never ran. Like rakudo, mutsu now
runs every END block, then prints the collected exceptions on stderr under
`Some exceptions were thrown in END blocks:`, and the exit status stays what
the program set: `exit 3` still exits 3, and a test file whose tests all passed
still exits 0 (Rakuish's `t/120-sync-command.t`, #22536).
