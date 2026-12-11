Repeating a gather with `xx` now preserves its producer. Each repeated List
pulls on demand, and repetitions of an existing Seq share its cache. (#20531)
