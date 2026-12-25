# What a `.map` block keeps of `$_` writes through to the array

`my @p = @i.map({ a => $_ }); @p[0].value = 9` now changes `@i[0]`, as in Rakudo.
So does a closure or a `my $x := $_` made in the block, a routine the topic is
passed to that keeps its `\x` parameter, and a `-> $v is rw` parameter the block
hands on (#23935). `$_ := 5` in the block no longer writes the array.

A Pair written inside a call argument (`f([a => $x])`, `f(do { my $p = a => $x; … })`)
keeps `$x` as its value too, instead of a copy.
