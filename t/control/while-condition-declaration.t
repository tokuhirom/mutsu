use v6;
use Test;

# A variable declared in the condition of a loop is made once, on entry to the
# scope around the loop (#23527).

plan 9;

{
    my @seen;
    while (my $n++) < 3 { @seen.push: $n }
    is-deeply @seen, [1, 2, 3], 'while (my $n++) < 3';
    is $n, 4, 'the variable outlives the loop';
}
{
    my @seen;
    until (my $n++) > 2 { @seen.push: $n }
    is-deeply @seen, [1, 2, 3], 'until (my $n++) > 2';
}
{
    my @seen;
    loop (; (my $n++) < 2;) { @seen.push: $n }
    is-deeply @seen, [1, 2], 'loop (; (my $n++) < 2;)';
}
{
    my $passes = 0;
    repeat { $passes++ } while (my $n++) < 3;
    is $passes, 4, 'repeat { } while (my $n++) < 3';
}
{
    my $passes = 0;
    $passes++ while (my $n++) < 3;
    is $passes, 3, 'the statement modifier form';
}
{
    my @seen;
    for ^2 { while (my $n++) < 2 { @seen.push: $n } }
    is-deeply @seen, [1, 2, 1, 2], 'a new variable for each run of the enclosing block';
}
{
    my @got = do while (my $n++) < 3 { $n };
    is-deeply @got, [1, 2, 3], 'do while';
    my $left = 3;
    my @seen;
    while my $x = $left-- { @seen.push: $x }
    is-deeply @seen, [3, 2, 1], 'an initialized declaration assigns on every pass';
}
