# A package alias of a compound-named class binds in a direct call

`package P { class In::K {}; my constant T = In::K; our sub h(T $x) {} }`
left the alias `T` to be looked up when `P::h(...)` bound its argument, and
that lookup reached a caller's own `my constant T = Str` (#21726). The
compiler now settles such an alias to the class it names (`P::In::K`) when
the signature compiles, as it already did for a class with a plain name.
