# A role body runs once again in a unit that starts with `use`

`use Test; role R { note "b" }; class C does R { }` printed `b` twice. The
compiler gives a forward-declaration shell to every type that follows the first
statement that may run user code, so that code can name a later type; the shell
composes the class (running the role body) and the in-place declaration composes
it again. In a unit with a leading `use`, the BEGIN prologue's end marker and
the point where `$*CU.add-check-code` closures run counted as such code, so
every type after the `use`s was shelled (#21526, cause 1).

Both now count as code only when the parse actually queued check code (a check
closure may name a later type, which then still needs its shell). The other half
of #21526 -- a composing class's attribute trait running twice when the role
body names `$?CLASS` -- remains open.
