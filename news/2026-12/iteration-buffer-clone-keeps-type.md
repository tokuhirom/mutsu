# An IterationBuffer's clone is an IterationBuffer again

Since `IterationBuffer` became a storage view (ADR-12700, #20091), `.clone`
copied it as a plain `List`. A `multi` with an `IterationBuffer:D`
candidate then picked its `@a` candidate for the copy, and
Array::Sorted::Util's `t/05-iterationbuffer.rakutest` died in `@a.splice` on a
`List` (#20115). The clone is now a view of the copied storage node: an
`IterationBuffer` with its own elements, as in rakudo.
