# A raw slurpy over an array binds its elements with no name writeback

When an array is passed to a `*@v is raw` or `+@v is raw` parameter
(`f(@arr)`), each slurpy element is `@arr[idx]`'s own container, promoted in
place. The binder used to also queue a per-element writeback by name for each
of them, which only re-stored at exit the value the body had already written
through that container. It no longer does (ADR-19693 D1, stage 4's B1 slice),
so an array source of a raw slurpy is no longer a by-name route.

A gdb count of the slurpy-element writebacks drops from 6 to 3 on
`sub-onearg-param-is-raw-aliases-variables.t` and from 2 to 0 on
`signature-binding-gaps.t`; the three left are anonymous `$ = 1` arguments.
`t/routines/signature/sub-variadic-param-is-raw-writes-through.t` pins rakudo's
answers for raw slurpy elements: writes seen during the call, kept across a
`die`, and made from a closure or a `start` block.
