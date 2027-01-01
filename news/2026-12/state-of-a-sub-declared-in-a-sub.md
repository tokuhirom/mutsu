# The `state` of a `my sub` belongs to one call of the routine around it

A `my sub` is a new closure in each call of the routine that declares it, with
`state` variables of its own. After the call had ended, mutsu could take those
of another call (#25991): with

    sub mk { my sub h { state $n = 0; ++$n }; sub { h() } }

two closures from `mk()` counted on together, and `my &f = mk()` of a `mk` that
answers `&h` lost what `h()` had counted before. Both keep their own now.
