# Builtin constructors read a `.map` over a gather to its end

`Buf.new((gather { take 7 }).map({ $_ }))` built `Buf:0x<00>`, and `Set.new`,
`Bag.new` and `Array.new` of the same argument came out empty. `.map` and
`.grep` on a plain gather stream it through a `LazyList` pipe, which a
builtin that reads its arguments through pure code cannot pull. The builtin
argument read that already runs a plain gather now also pulls a pipe that is
not lazy to its end, for every builtin that iterates or caches its argument;
an infinite one (`(1..*).map(&f)`) is left alone (#20564).
