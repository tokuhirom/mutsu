# Exports routine traits that record when they run (#20097).
my @ran;
multi trait_mod:<is>(Routine $r, :$recorded!) is export { @ran.push: $r.name }
multi trait_mod:<is>(Routine $r, :$noop!) is export { }
sub traits-ran() is export { @ran.List }
