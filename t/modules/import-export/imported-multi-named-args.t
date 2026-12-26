use lib $*PROGRAM.parent(3).add("lib");
use Test;
use ImportedMultiNamed;

# An imported multi called with named arguments, or whose winner has named
# parameters, binds through the light path when nothing its declaring scope
# or the call hands over needs the general one (#21074). Each call runs in a
# loop, as a call site settles on its path after a few.
plan 27;

sub hot(&code) { my $last; $last = code($_) for ^300; $last }
my @k = 3, 4;
my ($d, $i, $x) = 2, 1, 0.5e0;

is hot({ basis($d, $i, $x, knots => @k) }), '2 1 0.5 3,4', 'positionals and a named array';
is hot({ basis($d, $i, $x) }), '2 1 0.5 1,2', 'the named one left out';
is hot({ basis(:$d, :$i, :$x, :knots(@k)) }), '2 1 0.5 3,4', 'all named';
is hot({ basis(:degree($d), :index($i), :argument($x)) }), '2 1 0.5 1,2', 'by alias names';
is hot({ basis($d, $i, Whatever) }), 'whatever', 'a type object argument';
is hot({ value(:$d, :$i, :$x, :knots(@k)) }), '2 1 0.5 3,4', 'is copy of an array';
is @k.join(','), '3,4', 'the array passed by name is unchanged';
is hot({ outer($_) }), 29910, 'a winner calling a routine and reading a my of its module';
is hot({ outer($_, plus => 5) }), 29915, 'with the named argument';
is hot({ outer('q', plus => $_) }), 'q2997', 'the sibling, reading a constant';
my $rat = 1.5;
throws-like { outer($rat) }, X::Multi::NoMatch, 'no candidate';
throws-like { outer(1, :nope) }, X::Multi::NoMatch, 'an unknown name';
throws-like { basis(-1, 0, 1) }, X::Multi::NoMatch, 'a value the type excludes';
dies-ok { basis(1, 0, 'str') }, 'an exception from the body';
is hot({ basis($d, $i, $x) }), '2 1 0.5 1,2', 'and the calls after it';

{
    my @a;
    hot({ grown(@a, with => $_) });
    is @a.elems, 300, 'a positional array is the caller\'s';
    my @b;
    hot({ grown(7, to => @b) });
    is @b.elems, 300, 'so is one passed by name';
}
is hot({ deferred(1) }), 'inta>numb', 'callsame, defaults of each';
is hot({ deferred(1, tag => 'z') }), 'intz>numz', 'callsame passes the name on';
is hot({ twice(4, n => 1) }), 's:4:2', 'samewith';
is hot({ rest(1, :a, :b) }), 'a,b', 'a slurpy hash';
{
    my Int $n = 0;
    hot({ changes($n, by => 2) });
    is $n, 600, 'is rw';
}
is hot({ closes(3) }), '5,8', 'a winner with a block';
{
    my $*DYN = 100;
    is hot({ dynamic(1) }), 103, 'a dynamic variable of the caller';
}
{
    sub helper($x) { 'mine' }
    my $factor = 'mine';
    is hot({ outer(1) }), 110, 'the caller\'s own names do not answer for the module\'s';
}
{
    my %named = plus => 3;
    is hot({ outer(1, |%named) }), 113, 'names from a slip';
}
my $pair = plus => 3;
throws-like { outer($pair) }, X::Multi::NoMatch, 'a Pair value is positional';
