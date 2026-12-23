# `my $l = @a.list` holds the Array again

`.list`, `.eager` and `.cache` of an Array answer the Array itself. A change
earlier this month (#23403) made a stored one a List of its elements, so
`my $l = @a.list; $l.push(4)` died. A stored `@a.rotate(1)` is a Seq again too.
