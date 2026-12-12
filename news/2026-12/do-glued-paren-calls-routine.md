# `do(...)` calls a routine named `do`

`do` followed directly by `(` is no longer the statement prefix: like rakudo's
keyword boundary, the glued paren makes it an ordinary call, so a `:&do` named
parameter, a `my &do` lexical or a `sub do` is invoked. `do (...)`, `do EXPR`
and `do { }` keep their prefix meaning.

Math::RungeKutta takes a `:&do` callback and calls `do($parameter, @values)`;
its `t/01-rk-integrate.t` and Math::Model's `t/basic.t`, which integrates
through it, now pass like raku (#21093).
