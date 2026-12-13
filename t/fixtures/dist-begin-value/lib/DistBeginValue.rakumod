unit module DistBeginValue;
# zef's CLI reads its version this way (`my $VERSION = BEGIN
# $?DISTRIBUTION.meta<version>`), in a routine and at the unit's top level.
my $top = BEGIN $?DISTRIBUTION.meta<version>;
sub begin-versions is export {
    my $in-sub = BEGIN $?DISTRIBUTION.meta<version>;
    "$top $in-sub"
}
