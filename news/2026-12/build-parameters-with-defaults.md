# `BUILD` and `TWEAK` parameters with defaults bind on the short path

`submethod BUILD(:$!a = 3, :@!b = Empty, :$!c = Whatever)` used to give up the
short construction path because its parameters have defaults, also when the call
supplied every argument. A default that is a constant, an empty list or hash, or
a type name is now stored directly; a computed default (`:$!b = $!a + 1`) is
evaluated as before.
