# Method calls stop saving a table of name aliases

`$CALLER::x := …` used to record a name alias that every variable read could follow. Since it binds the
caller's own container instead, nothing wrote to that table any more, but each method call still saved and
restored it, and several fast paths still asked whether it was empty. The table, its reads and the
counter behind it are gone (#23868).
