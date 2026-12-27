use v6;
use Test;

# A `CATCH` around the pull of a `gather` resumes the body where it died.

plan 23;

{
    CATCH { default { .resume } }
    my @g = gather { die "o"; take 1; die "p"; take 2 };
    is-deeply @g, [1, 2], 'an array assignment';
    my @f;
    for gather { die "o"; take 1; die "p"; take 2 } { @f.push($_) }
    is-deeply @f, [1, 2], 'a for loop';
    my @l = lazy gather { die "o"; take 1; die "p"; take 2 };
    is @l[0], 1, 'the first element of a lazy gather';
    is @l[1], 2, 'the next one';
    is (gather { die "o"; take 1; take 2 }).join(","), '1,2', '.join';
    is "{gather { die "o"; take 1; take 2 }}", '1 2', 'a string';
    is ([+] gather { die "o"; take 1; take 2 }), 3, 'a reduction';
    my ($a, $b) = gather { die "o"; take 1; take 2 };
    is-deeply ($a, $b), (1, 2), 'a list assignment';
    is (gather { for 1..3 { die "o" if $_ == 2; take $_ } }).elems, 3, 'a loop in the body goes on';
    is (gather { sub q { die "o"; 5 }; take q() })[0], 5, 'a routine that the body calls';
    is-deeply (gather { take 1; take (gather { die "i"; take 2 }).list }).List, (1, (2,)), 'a gather in a gather';
    sub made { gather { die "o"; take 1 } }
    is made().list, 1, 'a gather made elsewhere';
}

# The handler sees the variables of the block that installed it.
{
    my $n = 0;
    my @seen;
    CATCH { default { @seen.push($n); $n++; .resume } }
    my $g = gather { my $n = 9; die "o"; take $n; die "p"; take $n };
    is-deeply $g.list, (9, 9), 'the body keeps a variable of the same name';
    is-deeply @seen, [0, 1], 'the handler reads its own';
    is $n, 2, 'and writes it';
}

sub shadowed {
    my $x = 6;
    CATCH { default { $x = 7; .resume } }
    my @a = gather { die "o"; take $x };
    (@a, $x)
}
is-deeply shadowed(), ([7], 7), 'the body sees what the handler stored';

{
    my @log;
    CATCH { default { @log.push("out"); .resume } }
    my @a = gather { CATCH { default { @log.push("in"); .rethrow } }; die "o"; take 1 };
    is-deeply @a, [1], 'resumed after the handler in the body threw it again';
    is-deeply @log, [<in out>.Slip], 'both handlers ran once';
}

# A handler that does not resume ends its block.
{
    my @log;
    {
        CATCH { default { @log.push(.message) } }
        my @g = gather { take 1; die "o"; take 2 };
        @log.push("not reached");
    }
    is-deeply @log, ["o"], 'a handled exception leaves the block';
}

my $c = 3;
throws-like { my @a = gather { die "x$c"; take $c } }, X::AdHoc, message => "x3",
    'throws-like around a gather';

# The routine that has the handler calls the code that reads the gather: the
# handler still sees the routine's own variables.
{
    my @log;
    sub handled(&code) {
        my $seen = 5;
        CATCH { default { @log.push($seen); $seen++; .resume } }
        code();
        @log.push("end $seen");
    }
    my @a;
    handled { my $seen = 1; @a = gather { die "o"; take $seen; die "p" } };
    is-deeply @a, [1], 'resumed by the caller of the reader';
    is-deeply @log, [5, 6, "end 7"], 'the handler reads and writes its own variables';

    my $count = 0;
    sub counted(&code) { CATCH { default { $count++; .resume } }; code() }
    counted { @a = gather { die "o"; take $count; die "p"; take $count } };
    is-deeply @a, [1, 2], 'the body sees what the handler wrote';
}
