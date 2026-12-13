# `::("C")` finds a routine's `my class C` before its declaration runs

A lexical type is bound for its whole scope at compile time. In a routine
that declares `my class C`, rakudo resolves `::("C")` to that class even in a
statement before the declaration, in every entry of the routine. mutsu bound
the indirect-lookup name only when the declaration statement ran, so the
lookup failed with "No such symbol 'C'" on a later entry.

The indirect lookup now also asks the running code for a lexical class it
declares under that name, and answers the registered type (#22010).
