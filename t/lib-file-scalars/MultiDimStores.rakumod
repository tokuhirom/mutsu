unit module MultiDimStores;
my @a = 1, 2, 3;
our @o = 1, 2, 3;
my %h = k => 1;
sub store-my($i) is export { @a[3; $i] = $i }
sub store-our($i) is export { @o[3; $i] = $i }
sub store-hash($i) is export { %h{"r"; "c$i"} = $i }
sub store-star($i) is export { @a[3; *-1] = $i }
sub stored is export { @a, @o, %h }
