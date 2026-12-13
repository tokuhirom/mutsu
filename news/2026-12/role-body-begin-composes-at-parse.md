# A role whose body holds a BEGIN composes at parse time

`role R { BEGIN @log.push(1); method r { } }; class C does R { }` kept both
compositions for the run: the `BEGIN` ran at parse time, but the replay it
left in the role body was taken for a statement that runs at each
specialization, and every later `BEGIN` of the unit was held in the prologue
behind the class. The replay runs once, ahead of the mainline, so the role
and the class now compose when the parser closes them (#20911 slice 5).
