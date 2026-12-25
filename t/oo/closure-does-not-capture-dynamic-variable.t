use Test;

# A dynamic variable is looked up through the callers. A closure that is run
# after the routine that made it returned does not see that routine's variable.

plan 18;

sub returned { my $*A = 7; return { $*A // "none" } }
is returned()(), "none", 'a block that a routine returned';
{
    my $*A = 1;
    is returned()(), 1, 'it sees the variable of its caller';
}

sub by-name { my $*A = 7; my $f = { $*A // "none" }; $f }
my $f = by-name;
sub call { $f() }
is call, "none", 'a block returned through a variable';
{
    my $*A = 1;
    is call, 1, 'called through another routine';
}

sub nested { my $*A = 7; return { my $c = { $*A // "none" }; $c() } }
is nested()(), "none", 'a block in the block';

sub an-array { my @*A = 7; return { @*A.elems } }
throws-like { an-array()() }, X::Dynamic::NotFound, 'an array';

sub mapped { my $*A = 7; (1, 2).map({ $*A // "none" }) }
is-deeply mapped.List, ("none", "none"), 'map over a list, run after the return';
sub grepped { my $*A = 7; (1, 2).grep({ ($*A // 0) == 7 }) }
is-deeply grepped.List, (), 'grep';
sub sequence { my $*A = 7; (1, { $*A // "none" } ... *) }
is-deeply sequence[^3].List, (1, "none", "none"), 'the generator of a sequence';
sub evaluated { my $*A = 7; return { EVAL '$*A // "none"' } }
is evaluated()(), "none", 'an EVAL in the block';

# While the routine runs, it is among the callers.
sub inside { my $*A = 7; my $c = { $*A++ }; $c() for ^3; (1, 2).map({ $*A++ }).eager; $*A }
is inside, 12, 'a block that the routine calls itself writes the variable';
sub sorted { my $*A = 7; (3, 1, 2).sort({ $*A * $_ }).List }
is-deeply sorted, (1, 2, 3), 'sort in the routine';
sub started { my $*A = 7; start { $*A // "none" } }
is (await started), 7, 'a start block keeps the variable of where it was started';
sub then { my $*A = 7; Promise.kept(1).then({ $*A // "none" }) }
is (await then), 7, 'and so does a block for then';

my $*A = 5;
my $count = { $*A++ };
$count();
sub own { my $*A = 1; $count(); $*A }
is own, 2, 'a block of the mainline writes the variable of its caller';
is $*A, 6, 'and not the one of the mainline';

# Variables of one name with different sigils are different variables.
throws-like { @*A.elems }, X::Dynamic::NotFound, 'an array is not found through a scalar of the name';
throws-like { %*A.elems }, X::Dynamic::NotFound, 'nor is a hash';
