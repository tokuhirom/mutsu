# `.grep` with `:k`, `:kv` and `:p` matches as it is read

`.grep` with one of these adverbs ran its matcher over the whole list, and the
callback of a `.map` below it too, before it gave the first answer. Rakudo
matches an element when the next answer is asked for, which a matcher with an
effect shows:

```raku
my @a = 1..3;
for @a.grep({ print "m$_ "; True }, :k) { print "[$_] " }
# m1 [0] m2 [1] m3 [2]       (was: m1 m2 m3 [0] [1] [2])

say (1..3).map({ print "s$_ "; $_ }).grep(* > 1, :p).head(1);
# s1 s2 (1 => 2)             (was: s1 s2 s3 (1 => 2))
```

An element pushed to the array while it is read is matched as well. A matcher
nobody can see running, and a reader that takes every answer, still use one
loop.
