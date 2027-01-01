constant B = 4;
constant L = [1, 2];
sub store-b is export { B = 5 }
sub add-b is export { B += 5 }
sub read-b is export { B }
sub store-l is export { L = 7, 8; L }
