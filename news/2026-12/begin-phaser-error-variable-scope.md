BEGIN and CHECK phasers now preserve the enclosing `$!` while their bodies
run. An exception caught inside a prologue BEGIN, including one raised by an
EVAL, stays visible to that phaser and no longer leaks into the unit mainline.
