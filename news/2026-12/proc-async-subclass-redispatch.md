# A Proc::Async subclass override re-dispatches to the built-in method

A user subclass of `Proc::Async` that overrides `start` and re-dispatches to
the built-in one (Proc::Async::Timeout's `state &parent-start-method =
nextcallee`) failed both ways: the method object `nextcallee` hands out — the
same one `Proc::Async.^find_method('start')` returns — died with "No native
method 'start' on 'Proc::Async'", and `callsame` re-entered the override until
the stack ran out.

Both now reach the class's method rows through the owner its instances carry
(`carried_state::owners_of`): the native method-object call falls back to it
for a class it does not name, and the end of a deferral chain under a built-in
ancestor tries it before the by-name call that found the override again
(#21492).
