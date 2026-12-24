unit module ReadonlyMapModule;

my %map is Map = a => 1;
my @list is List = 1, 2;

sub assign-map() is export { %map = b => 2; %map }
sub assign-map-key() is export { %map<b> = 2; %map }
sub assign-list() is export { @list = 3; @list }
sub assign-list-element() is export { @list[0] = 3; @list }
sub own-variables() is export { my %map; my @list; %map = b => 2; @list = 3, 4; %map<c> = @list; %map }
