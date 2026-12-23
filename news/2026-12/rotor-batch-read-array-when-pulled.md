# `.rotor` and `.batch` kept in a scalar read the array when they are pulled

`my $r = @b.rotor(2); @b.push(5, 6); say $r` shows the pushed elements again, also for `.batch`, a binding, and `@b.values.rotor(2)`. The lists they cut still hold the containers of `@b`.
