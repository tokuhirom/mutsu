# A routine trait argument sees what a BEGIN stored into an outer lexical

Native::FindVersion's `t/01-basic.t` computes a library version in a `BEGIN` block and
declares `sub __addvdi3(...) is native($lib-name, $version) {*}`. The trait argument is
evaluated when the routine is registered, at BEGIN time, and on mutsu it read `$version` as
`Any`. NativeCall then guessed the unversioned `libgcc_s.so`, which does not exist, and the
call died with "Cannot locate native library" (#19878).

A named sub's registration runs its trait arguments as declaration chunks that read the
declaring frame's lexicals by name. The declaring frame keeps the env mirror only for the
names its lazily-registered declarations read (#10960). For a sub, that bounded set
(`note_sub_decl_env_sync`) covered the body and the signature's declaration-time expressions,
but not the routine's own trait arguments. A class declaration already counts its traits. So
`$version`, written by the BEGIN into its slot only, never reached the env the trait argument
read.

The bounded set now also folds the by-name reads of every trait argument of the sub's
declaration plans. `t/oo/trait/routine-trait-arg-reads-begin-assigned-lexical.t` pins it with
values checked against rakudo, and Native::FindVersion passes all of its test files again.
