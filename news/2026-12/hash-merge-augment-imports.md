Augmented methods on built-in types now resolve functions imported by their declaring module. Calls on a hash variable also preserve named arguments declared by an augmented method, including `:!positional-append` on `Hash::Merge`'s `Hash.merge`.

The ecosystem sweep's `--only` option also accepts a named legacy REA distribution, allowing `Hash::Merge` to be measured directly while the automatic corpus remains limited to fez.
