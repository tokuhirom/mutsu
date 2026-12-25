# `$Local` stays the variable when the class or module also declares a type `Local`

In `class A { my $Local = 1; my class Local { }; method m { $Local } }` the
method got the type (#24180). The same held for a role, an `enum` and a `subset`,
and for the subs of a module. Both names now keep their own meaning.
