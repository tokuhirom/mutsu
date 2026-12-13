# `$b<k>++` on a user BagHash subclass steps the stored weight

On an instance of `class B is BagHash {}`, `$b<a>++` read the weight but wrote
the stepped value somewhere other than the instance's backing storage, so the
count never changed, while `$b<a> = 3` worked (#21569). The increment and
decrement forms (`++`/`--`, prefix and postfix) now read the weight from the
instance's `__baggy_data__` and write it back through the same store an element
assignment uses; a weight stepped back to zero removes the key, and `MixHash` /
`SetHash` subclasses behave the same way.
