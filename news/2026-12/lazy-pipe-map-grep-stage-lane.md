# A `.map`/`.grep` stage on a lazy pipe skips the by-name dispatcher

Some receivers of a `.map` or `.grep` have to grow a lazy stage rather than be
forced. They are:

- a lazy pipe;
- an infinite sequence;
- a gather;
- a cat pull;
- a not-yet-run map/grep `Seq` (`(^9).grep(...).map(...)`).

The VM's lazy lane leaves those calls alone on purpose. The method table
cannot take them either, because an unsettled `Seq` is no table receiver. So
they fell through to the general tail of `try_compiled_method_or_interpret`.
There the by-name dispatcher's lazy step handed them, after its whole probe
chain, to the same routines `Any`'s `map`/`grep` rows call. Those routines
append the stage, or chain onto the upstream map/grep source.

Such a call now runs `dispatch_map_method` / `dispatch_grep_method` directly,
after the receiver's lazy pull (`lazy_receiver_pull`) and unless user code
overrides the method (#20195). Laziness and on-demand pulling are unchanged: a
gather pipe is still pulled only as far as its stages need.

`@d.grep(* %% 3).map(* * 2)` plus an infinite `(1..*).grep(...).map(...)[2]`,
run 5,000 times, went from 0.19 s to 0.16 s in a release build.

Two older divergences turned up on the way and are filed:

- #20230: mutsu's `Test::is` passes a lazy `Seq` that rakudo's fails;
- #20219: `(1..3).sort(:k)` returns indices where rakudo ignores `:k`.
