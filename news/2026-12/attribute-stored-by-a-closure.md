# `$!x = @a` in a closure of a method stores into the attribute's container

`method store($v) { my $c = { $!x = $v }; $c() }` with an array or a hash gave
the attribute a new container, so a list or a `:=` binding that held the old one
kept the old value.
