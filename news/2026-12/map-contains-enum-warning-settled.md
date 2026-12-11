# `Map.contains(enum)` inside a routine no longer abandons the routine body

`Map.contains` (and `.index`) warn that they look at the Map's `.Str`
representation. A pure method row raises that warning as a resumable signal,
which the native dispatch lane settles where it is raised. A call with an enum
needle reaches the same row through the interpreter's method dispatch instead,
and there the signal unwound. The enclosing routine boundary then applied its
resume value as an explicit `return`, so the rest of the routine body never ran
and no warning was printed.

`vm_call_method_with_values`, the VM's entry into the interpreter's method
dispatch, now settles a resumable warning at the call site as the native lane
does: it prints the warning and resumes, or offers it to an active
`CONTROL { when CX::Warn { .resume } }` handler. Colorizable's
`subset AcceptedStrColor of Str where { Color.enums.contains($_) }` now accepts
enum colors, and the distribution's first two subtests pass as on rakudo
(#20971).
