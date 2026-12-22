# `.share` of a `.schedule-on` Supply delivers on the scheduler

`$supply.schedule-on($*SCHEDULER).share` handed its values over on the thread
that emitted them, so a blocking tap or `map` behind it held up the emitter. It
taps its source through the scheduler now, as Rakudo's does. The other
transforms (`map`, `grep`, `do`, `unique`, ...) already did (#9932).
