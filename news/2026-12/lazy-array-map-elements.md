# `.map({ $_ })` on a lazy array no longer comes out empty

With `my @a = 1..Inf`, a kept `my $s = @a.map({ $_ })` had no elements when the block returned its element, or could write it. It now reads the array lazily, like any other block does. The same holds for the other methods that work on an array's element containers.
