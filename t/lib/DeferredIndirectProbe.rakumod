unit module DeferredIndirectProbe;

# Plain routines ADR-21203 defers when this unit comes from the
# precompilation cache, reached only by an indirect name (`&::($name)`), as
# ProcStats::Handlers picks its handler.
sub extract-linux() { 'linux handler' }
sub extract-other() { 'other handler' }

sub choose-handler(Str $os --> Code) is export {
    my $name = 'extract-' ~ $os;
    &::($name) or die "Unknown handler: '$name'";
}
