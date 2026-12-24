# END phasers of a program that never started do not run

`INIT { exit }; END say "end"` no longer prints `end`. As in Rakudo, the END
phasers of a program or an `EVAL` count from the start of its mainline, so one
that is left in a CHECK, INIT, PRE or ENTER phaser, by `exit` or by an
exception, runs none of its own. The END phasers of modules it loaded still run
(#23640).
