# A worker no longer loses a module's routines while the main thread registers them

A cache-served module registers its routines on first use, and `CORE::.keys`
(or `MY::`, `EVAL`) registers all of them at once. A closure created on the
main thread and run on a worker resolves names through the main thread's
routine tables, and it could read them between the moment the main thread took
those registrations out and the moment it replayed them. A `start { diag ... }`
or a Log::Async tap calling Test's `diag` then intermittently died with
`Unknown function: _diag` (Jupyter::Kernel's `t/05-autocomplete.rakutest`).
Another thread now reads the tables as they stood before the registration
started, and registers what it needs itself (#22503).
