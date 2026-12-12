# A wrap of an imported routine runs when the routine is called

A call of an imported routine goes straight to its definition (ADR-8751), and
since a wrap chain moved onto the routine's cell (ADR-20889 W1) that path never
looked at it: after `&color.wrap(-> | { "" })`, `color(...)` still ran the
original. Grammar::PrettyErrors silences Terminal::ANSIColor this way for
`:!colors`, so its reports kept their escape codes. A wrapped imported routine
is now called as its code object, which runs the chain (#21437).
