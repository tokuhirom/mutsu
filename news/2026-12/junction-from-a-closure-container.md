# A junction a closure hands back in a variable autothreads

`my $x = 1|2; my &f = { $x }; f() == 2` compared the variable's container
instead of threading over the junction. Binary operators now look through the
container (#23234).
