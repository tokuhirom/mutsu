# Method frames move argument values instead of copying them

When the light method frame (the frame most planned method calls take) bound its parameters,
it copied every argument value twice: from the call's argument list into the bound parameter
list, and from there into the parameter's local slot. Each copy bumps a reference count, and
each list was then dropped with one more decrement per value. The frame now moves an argument
into the bound list, and moves a bound value into its slot when that slot is the last one that
reads it. Marking parameters read-only also reads a per-method table now instead of checking
each parameter's traits on every call.

On the Grid-graph application benchmark (40×40), this saves about 2.5% of the instructions.
Part of #18267.
