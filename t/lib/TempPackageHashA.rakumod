our Int %v = a => 1;
sub add-b is export { %v<b>++ }
sub show-a is export { %v.raku }
