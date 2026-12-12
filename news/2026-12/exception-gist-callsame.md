# `callsame` from a user exception `gist` reaches `Exception.gist`

`X::Protocol::HTTP` declares `method gist { return callsame unless $.origin;
... }`. On mutsu that `callsame` landed on `Mu.gist`, so the exception gisted
as `X::Protocol::HTTP.new(...)` instead of its message, and a bare
`method gist { callsame }` recursed until the stack overflowed. The default
`Exception.message`/`.gist`/`.Str` rendering of an exception instance is now
one function (`Interpreter::exception_default_render`). The method-deferral
bridge answers a `gist`/`Str`/`Stringy` `callsame` of an exception from it, so
the deferral gets the message (and the backtrace once thrown), and a subclass
of `X::AdHoc` its payload. X::Protocol's own test suite is now green (3/3
files) (#21255).
