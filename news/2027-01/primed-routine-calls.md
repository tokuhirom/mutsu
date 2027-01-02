# Calls of a routine made with `.assuming` are faster

`my &g = &f.assuming(1); g(2)` ran the general call path each time, which
merges the primed and the given arguments through a table of named ones. With
positional primers only (`*` included), the call now puts them in front of its
own arguments and runs the body as a direct call of `&f` would. This also
checks the return type the routine declares, which these calls skipped.
