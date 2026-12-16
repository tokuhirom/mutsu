# The BEGIN log lists the `is native` traits a warm load may defer

ADR-18012 S2a. A module's first recorded load now lists, in its BEGIN log, each
routine declaration whose only user trait is `is native` and whose trait was
applied by the shipped NativeCall candidate. That candidate is reviewed once
and pinned by the content hash of `modules/Rakudo-Core/lib/NativeCall.rakumod`
(`src/runtime/begin_replay/native_trait.rs`); a test fails when the file
changes, so an edit forces the review to be redone.

Nothing is deferred yet: S2b will apply a listed trait at the declaration's
first use on a warm load. `use MagickWand` lists 670 of its 675 traits, which
are about 72% of its warm load.
