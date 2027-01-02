unit module NamedBlockCaller;
sub lease(:&admit) is export { my $owner = admit(); $owner }
