# No package block: the variables are lexicals of the file.
my %seen;
my %named = k => 'module';
my $misses = 0;

sub file-look($a, $b) is export {
    my $key = $a ~ '|' ~ $b;
    return %seen{$key} if %seen{$key}:exists;
    $misses++;
    %seen{$key} = $a * $b;
    return %seen{$key};
}
sub file-clear() is export { %seen = %() }
sub file-misses() is export { $misses }
sub file-named($k) is export { return %named{$k} }
