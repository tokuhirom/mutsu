# A refused assignment no longer affects the next bind

After `$r = %h` was refused (`$r` bound to a List with `:=`, or declared
`Int`) and the error was caught, the next `:=` bound `%h` to its own value: in
`{ $r = %h; CATCH { default { } } }; my $q := %z.clone; $q<b> = 5` the
assignment changed `%h`. The same happened to `$obj.hash<key>:delete`.

`given $range[0] { $_ = 5 }` is refused, as an element of a List is.
