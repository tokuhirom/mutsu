# A closure that only reads variables captures just those variables

Creating `-> $x { $x + $i }` in a loop took about twice as long as in Rakudo and four
times as long as in Raku++. Each creation built a snapshot of its scope: the variable
`$i`, but also every system name of the frames around it. The body cannot observe any
of that except `$i`, because it reads its variables by number from the closure's own
array and names nothing else.

Such a body now gets an environment that holds only the variables it reads. This covers
arithmetic, comparison, string interpolation, method calls on values, element reads
(`@a[$x]`, `%h{$k}`), and the topic of the creating scope (`{ $_ + $k }`, `* + $k`). A body
that does anything else keeps the full snapshot.

Creating such a closure takes about half as long as before (#23858).
