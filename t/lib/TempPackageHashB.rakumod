unit module TempPackageHashB;
our Int %v = a => 1;
sub with-temp is export { temp %v = a => 78; %v<a> }
sub show-b is export { %v.raku }
