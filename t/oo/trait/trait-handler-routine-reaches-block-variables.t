use Test;

# A routine a user trait handler kept shares the variables of the block that
# declares it, and a sub declared in a loop's or condition's body keeps its
# variables apart from the program's own (#23430).
plan 17;

my %kept;
multi trait_mod:<is>(Routine $f, Bool :$kept!) { %kept{$f.name} = $f }

{
    my $runs = 0;
    sub counted is kept { ++$runs }
    %kept<counted>();
    is $runs, 1, 'the kept routine writes the block\'s variable';
    counted();
    is $runs, 2, 'and so does the sub called by name';
    is %kept<counted>(), 3, 'both of them count in one variable';
}

{
    my $n = 0;
    sub first-of-two is kept { ++$n }
    sub second-of-two is kept { $n += 10 }
    sub plain { $n }
    %kept<first-of-two>();
    %kept<second-of-two>();
    is $n, 11, 'two kept routines share a variable';
    is plain(), 11, 'with a plain sub beside them';
}

{
    my Int $typed = 3;
    sub bump-typed is kept { ++$typed }
    %kept<bump-typed>();
    is $typed, 4, 'a typed variable';

    my int $native = 3;
    sub bump-native is kept { ++$native }
    %kept<bump-native>();
    is $native, 4, 'a native variable';

    my @list = 1, 2;
    sub refill is kept { @list = 4, 5, 6 }
    %kept<refill>();
    is @list, (4, 5, 6), 'an array';
}

{
    my @seen;
    for ^2 {
        my $n = 0;
        sub in-loop is kept { ++$n }
        %kept<in-loop>();
        @seen.push: $n;
    }
    is @seen, (1, 1), 'each iteration of a loop has a variable of its own';
}

{
    my %early;
    %early<f> = &late;
    my $n = 5;
    sub late { ++$n }
    %early<f>();
    is $n, 6, 'a routine value taken before the declaration writes its variable';
}

my $outer = 1;
sub read-outer { $outer }

for ^1 {
    my $outer = 5;
    sub read-inner { $outer }
    is read-outer(), 1, 'a top-level sub does not read the loop body\'s variable';
    is read-inner(), 5, 'the sub of the loop body does';
}
is read-outer(), 1, 'nor does it after the loop';

if True {
    my $outer = 7;
    sub step-inner { ++$outer }
    step-inner();
    is $outer, 8, 'a sub in a condition\'s body writes that body\'s variable';
    is read-outer(), 1, 'and the top-level sub keeps its own';
}
is $outer, 1, 'the top-level variable is unchanged';
is read-outer(), 1, 'and is what its sub reads';
