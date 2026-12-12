# A native array attribute with an initializer is an `array[T]`

`has int @.a = 1, 2` built a plain `Array` (`.of` was `Mu`), while the same
attribute without an initializer, and `my int @a`, were `array[int]` (#21394).
The constructor's typed-container finalization skipped native element types,
on the assumption that only the uninitialized seed needed tagging. It now
tags them too, so `.WHAT`, `.of` and the native element rules apply, and a
native integer element is wrapped to its width on the way in
(`has uint8 @.b` given `(255, 256)` holds `[255 0]`), as a store into
`my uint8 @u` is.
