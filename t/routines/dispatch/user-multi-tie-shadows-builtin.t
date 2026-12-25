use Test;

# Two candidates of the program that tie make a call ambiguous, also when a
# builtin has their name (#24026).

plan 5;

{
    my multi none(Int $a) { 1 }
    my multi none(Int $b) { 2 }
    my multi none(Str $s) { 3 }
    for 1 .. 2 -> $x {
        throws-like { none($x) }, X::Multi::Ambiguous, "none, round $x";
    }
    is none('a'), 3, 'a call only one candidate takes is that one\'s';
}
{
    my multi abs(Int $a) { 1 }
    my multi abs(Int $b) is default { 2 }
    is abs(-7), 2, 'is default decides';
}
{
    my multi uc(Str $a) { 1 }
    my multi uc(Str $b) { 2 }
    my $x = 'a';
    throws-like { uc($x) }, X::Multi::Ambiguous, 'uc';
}
