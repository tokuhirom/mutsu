# A Failure key throws on a block's tail hash subscript

`my $code = { %h{$f} }; $code()` with `$f` an unhandled `Failure` returned
quietly, while `my $x = %h{$f}` threw (#21140). A block's tail and a `:=` of
an element read through the deferred element container, which never sank a
Failure index. Both subscript paths now share one check
(`Interpreter::failure_subscript`): an unhandled Failure throws the exception
it wraps, and a handled one keys by its `.Str`. Assigning through such a key
is the separate #21295.
