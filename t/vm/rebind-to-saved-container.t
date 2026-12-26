use Test;

# A routine that rebinds an outer variable and then binds it back to the
# container it saved (#24704).

plan 9;

{
    my $x = 1;
    sub t { my $old := $x; $x := 5; my $seen = "$old $x"; $x := $old; $seen }
    is t(), '1 5', 'the saved container keeps its value';
    is $x, 1, 'and the variable has it back';
    $x = 2;
    is $x, 2, 'as a container';
}
{
    my $*X = 1;
    sub t { my $old := $*X; $*X := 5; $*X := $old; }
    t;
    is $*X, 1, 'a dynamic variable';
}
{
    my $x = 1;
    my $y = 7;
    sub t { my $old := $x; $x := $y; $x := $old; $old = 3 }
    t;
    is "$x $y", '3 7', 'rebound to another variable in between';
}
{
    my $x = 1;
    my $z;
    sub t { my $old := $x; $x := 5; $z := $old; }
    t;
    is "$z $x", '1 5', 'the saved container bound to a third variable';
}
{
    our $o = 1;
    sub t { my $old := $o; $o := 5; $o := $old; }
    t;
    is $o, 1, 'an our variable';
}
{
    my @*A = 1;
    sub t { my @old := @*A; @*A := [5]; @*A := @old; }
    t;
    is-deeply @*A, [1], 'an array';
}
{
    my $x = 1;
    sub t { my \old = $x; $x := 5; $x := old; }
    t;
    is $x, 1, 'saved by a sigilless name';
}
