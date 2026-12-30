# `%h.push` pushes into the Array that the key holds

`%h<a> = @a; %h.push: (a => 4)` left `@a` alone and gave the hash a copy. It now
pushes into `@a`, as every other name for that Array sees. A typed Array checks
the value, a shaped one refuses it, and a new stack goes into the container that
`my $r := %h<a>` is bound to.
