unit module CSNCli;
use CSNConfig;
# A bare call of an imported sub, and elsewhere a `$` variable spelled like
# it (fez's Fez::CLI, #22183). `$?DISTRIBUTION` makes the warm load judge the
# cached, lowered tree.
our %config = user-config;
sub dist is export { $?DISTRIBUTION }
sub plugin is export { my $user-config = user-config; $user-config.keys.List }
