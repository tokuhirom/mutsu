# `my \z = $x` and `my $z := $!attr` are cheaper

A declaration that gives another name to a variable (`my \z = $x`), to an
element (`my \x = @a[1]`), to the topic of a `.map` block (`my \x = $_`) or to
an attribute (`my $z := $!p`) now puts the shared container in the variable's
own slot, without recording the alias by name first. A term that is captured by
a closure, read by name, passed as a named argument or given a type still takes
the general path.
