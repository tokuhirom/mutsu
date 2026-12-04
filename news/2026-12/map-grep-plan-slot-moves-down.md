# A lazy `.map`/`.grep` Seq's plan slot is defined below `Value`

A deferred `.map` or `.grep` keeps the loop-invariant setup of its callback
in a `MapGrepPlanSlot`. That setup is the compiled body, the classification
of its captures, and the names to save and restore around each pull. The
slot lives in the Seq's `SeqSource::MapGrep`, so `value::seq_body` named
`runtime::map_grep_plan`. That was the last upward reference from `Value`
(#10779).

The slot's data definitions move to a new leaf module,
`map_grep_plan_data`: `MapGrepPlanSlot`, `InlineLoopPlan`, `CaptureKey`
and `InlineLoopKind`. Their fields become crate-visible so that the code
that builds and runs a plan can stay in `runtime::map_grep_plan`, which
re-exports the types. No behaviour changes.

`Value`, the GC and the bytecode now name no layer above them. The
`check-layer-deps` baseline drops from 8 upward references to 7, and all of
them are the parser's parse-time calls.
