use v6;
use Test;

plan 6;

# `$*REPO`'s chain of repository objects is the module search structure
# (ADR-20604): a link a program takes off the chain is no longer searched,
# and one it binds is, wherever it sits.

my $root = $*TMPDIR.add("mutsu-20604-{$*PID}-{now.Num.subst('.', '')}");
my $a = $root.add('a');
my $b = $root.add('b');
.mkdir for $a, $b;
$a.add('Chained20604.rakumod').spurt:
    "unit module Chained20604;\nour sub which() \{ 'a' \}\n";
$b.add('Other20604.rakumod').spurt:
    "unit module Other20604;\nour sub which() \{ 'b' \}\n";

my $saved = $*REPO;

# A repository the registry put on the chain, then dropped with it.
CompUnit::RepositoryRegistry.use-repository(
    CompUnit::Repository::FileSystem.new(:prefix($a.absolute)));
is $*REPO.prefix.basename, 'a', 'use-repository puts the repository at the head';
PROCESS::<$REPO> := $saved;
try require ::('Chained20604');
ok $!, 'a repository taken off the chain is no longer searched';

# A link bound behind another program-bound link is searched in chain order.
PROCESS::<$REPO> := CompUnit::Repository::FileSystem.new(
    :prefix($b.absolute),
    :next-repo(CompUnit::Repository::FileSystem.new(
        :prefix($a.absolute), :next-repo($saved))));
require ::('Chained20604');
is ::('Chained20604')::('&which')(), 'a', 'a deeper bound link is searched';
require ::('Other20604');
is ::('Other20604')::('&which')(), 'b', 'the bound head is searched';

# The core modules (mutsu's bundled batteries) stay at the chain's tail.
lives-ok { require ::('Pod::To::Text') }, 'the core modules stay reachable at the tail';

PROCESS::<$REPO> := $saved;

# A repository a routine installs outlives the routine's frame.
my $c = $root.add('c');
$c.mkdir;
$c.add('SubRepo20604.rakumod').spurt:
    "unit module SubRepo20604;\nour sub which() \{ 'c' \}\n";
sub install() {
    CompUnit::RepositoryRegistry.use-repository(
        CompUnit::Repository::FileSystem.new(:prefix($c.absolute)));
}
install();
require ::('SubRepo20604');
is ::('SubRepo20604')::('&which')(), 'c', 'use-repository in a routine changes $*REPO for good';
PROCESS::<$REPO> := $saved;
