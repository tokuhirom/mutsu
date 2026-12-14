# `.?method` calls are as fast as plain method calls

An optional method call such as `$obj.?name` used to take the slow,
general dispatch path every time, even when the method existed. A hot
`.?name` site now remembers the method it found, like a plain `.name` call
does, and a call that finds no method still returns `Nil`. A recursive
walk up a tree through `self.parent.?name`, which XML::Class does for every
element name, costs about a quarter less per step.
