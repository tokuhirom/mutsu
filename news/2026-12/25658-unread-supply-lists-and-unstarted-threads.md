# The unread list of a supply shows its values inside another list

`(supply { emit 1; emit 2 }.list, 1).join("-")` was `-1`: the text of a list
that a supply or channel had not delivered yet was empty as long as it stood
inside another list. It is `1 2-1` now, as in Rakudo. `whenever Channel` with
the type object is an error, and so is `.join` or `.finish` of a `Thread` that
was not started (#25658).
