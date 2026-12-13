# `Seq.elems` asks a user PredictiveIterator's count-only

`Seq.new($it).elems` pulled every element when `$it` was a user class doing
`PredictiveIterator`; only mutsu's own array-backed iterator was asked for
its count. It now calls the class's `count-only` once and leaves the Seq and
the iterator unpulled, as Rakudo does, and an exception from `count-only`
reaches the caller (#21553).
