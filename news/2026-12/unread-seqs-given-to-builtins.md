# Built-ins read a `.map` inside the list they are given

An array can hold the result of a `.map` or a `.grep` that nothing has read yet: `my @x = [@a.map({ $_ * 2 }), 1]`. Built-ins that take the text or the elements of such an array saw that element as empty. `$fh.print(@x)`, `spurt $path, @x` and `run "echo", @x` wrote ` 1`, `"a".subst("a", @x)`, `.contains`, `.index`, `sprintf` and `@x.EVAL` used the same text, and so did `@x ~~ "2 4 6 1"` and `@x.grep("2 4 6")`. `Set.new(@x)`, `set(@x)`, the set operators and `.flat(:hammer)` lost the elements. They read the `.map` first now.

`$seq xx 2` also took the elements away from `$seq`: the variable was empty afterwards, and an array element repeated this way gave `((2, 4), ())`. The repetitions and the variable now share the elements, and the block of the `.map` runs once.
