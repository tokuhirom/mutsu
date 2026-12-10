# A twigil-less `has @a` or `has %h` keeps its writes between methods

A twigil-less array or hash attribute (`has @Dep;`, used as `@Dep` in methods) is
the attribute `@!Dep`. mutsu aliased it under its bare name `Dep`, which is a
scalar's spelling, so `@Dep` in a method was a stray local: a `push @Dep, ...` in
one method never reached the instance, and another method read nothing. The
alias is now registered under the variable's own name (`@Dep` for `@!Dep`,
`%h` for `%!h`), as `has $x` already was for `$!x`.

Dependency::Sort's `t/all.t` now passes, the same as on rakudo (#20957).
