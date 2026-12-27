# `"&A::f()"` in a string is a call

A string calls the code object of a qualified name, as it already did for `"&f()"`: `"&A::f(4)[1]"`, `"&A::B::f()"`, `"&::('f')()"`. Without a call the text stays as written.
