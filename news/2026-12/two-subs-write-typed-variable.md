# Two routines share an outer variable of any type

    { my Point $p = Point.new(x => 1);
      sub f { $p = Point.new(x => 2) }
      sub g { $p = Point.new(x => 3) }
      f; say $p.x }

printed 1: a variable of a class, a subset or a coercion type was not shared
between the block and its routines when two of them wrote it. It prints 2 now.
