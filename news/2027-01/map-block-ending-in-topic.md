# `for @a.map({ $n++; $_ })` is faster and writes through more often

A `.map` block that does something and then answers its topic now runs as a light call when its elements are pulled one at a time, as a `for` does. The loop variable is the array's own element there, also where it used to be a copy: when the array is reached through a `\q` parameter. `.iterator.pull-one` of such a map hands out the element too.
