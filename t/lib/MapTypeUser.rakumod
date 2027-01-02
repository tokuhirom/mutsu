unit module MapTypeUser;
my $loaded = Map.new("a", 1).raku;
our sub map-of-b is export { Map.new("b", 2).raku }
our sub map-at-load is export { $loaded }
our $map-name is export = do { Map.^name };
