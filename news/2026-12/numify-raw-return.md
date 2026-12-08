# A returned container numifies as its value

`sub g() is raw { $t }` with `$t = "x"` made `g() + 1` and `+g()` evaluate
to a number, as if the string were 0, instead of failing with
X::Str::Numeric as `$t + 1` does. The container such a routine returns
reached the arithmetic operators' and prefix `+`'s coercion still wrapped,
so the strict string check never saw the `Str` inside. Both now read
through the container first (#20497). A compound assignment through an rw
routine (`f() += 1`) therefore no longer stores 1 over a non-numeric string.
