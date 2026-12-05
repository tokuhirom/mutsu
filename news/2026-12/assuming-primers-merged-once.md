# A `.assuming`-made matcher gets each argument once

`@pod.first: &check-pod.assuming: *, $type` died with "Too many positionals
passed; expected 2 arguments but got 3". Since `.first` became a method-table
row (#20292), its matcher has been called through `call_sub_value`. That path
merged the `.assuming` primers into the arguments, then handed the merged list
to `call_compiled_closure`, which merged them again. The element filled the
`*` primer and `$type` was passed twice.

The merge is now one helper (`merge_assumed_args`) that both paths call. The
compiled body receives the call's own arguments and merges them once. This
fixes Pod::Contents and Sway::Config (#20308, #20309).
