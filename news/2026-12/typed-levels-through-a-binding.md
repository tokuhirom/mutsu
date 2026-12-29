### Levels created through a binding obey the container's element type

`my Int %h; my $x := %h<a><b>; $x = 3` stored a Hash in a hash of `Int`, where
the direct `%h<a><b> = 3` was refused. The same went for a parameter
(`f(%h<a><b>)`), a topic, a loop variable, and `$x.push(3)` with `$x := %h<a>`.
All of them now fail with the message of the direct store and leave `%h`
alone. When the element type is a container (`my Array[Int] %h`), the created
level has that type and goes on checking what is stored in it; it was a plain
Array.

The direct store shares the rules now, which fixes it for an element class
built on Hash (`class C is Hash {}; my C %h; %h<a><b> = 3`, which died) and for
`Mu` and `Associative` elements, which rakudo refuses.

`my $x := $s<a>` of an undefined `my Hash $s` or `my Array $s` can be assigned
to, `$x = 3` died before. So can the element of any typed scalar that is
declared in a loop.
