# `.raku` of an IO::Path subclass shows its SPEC

`IO::Path.raku` printed `:SPEC(...)` only for a plain `IO::Path` (or a mixin of one), and always
as `IO::Spec::Unix`. A user subclass of `IO::Path` lost the SPEC entirely, and a path built with
`:SPEC(IO::Spec::Win32)` printed the wrong one (#21170).

Rakudo omits `:SPEC` only when the class implies it: a SPEC-variant class such as
`IO::Path::Win32`, or a subclass of one. mutsu now follows that rule by checking the class's MRO,
and prints the instance's own `SPEC`, so `PA.new("foo").raku` is
`PA.new("foo", :SPEC(IO::Spec::Unix), :CWD(...))`, as on rakudo.
