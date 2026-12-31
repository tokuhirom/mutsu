use Test;

plan 22;

# A `take` in a handler or `LEAVE` hands its value out before what follows it
# in the body runs: the exception the handler ends with, or the code after a
# `.resume` (#25713).

sub first-of(Mu \values, Int $n) {
    my @got;
    for values { @got.push: $_; last if @got == $n }
    @got
}

sub rethrowing { lazy gather { CATCH { default { take 7; .rethrow } }; take 1; die "a" } }
is-deeply first-of(rethrowing, 2), [1, 7], 'a value taken before a rethrow is handed out';
throws-like { first-of(rethrowing, 3) }, X::AdHoc, message => 'a', '... and the next pull dies';
{
    my \g = rethrowing.cache;
    is-deeply (g[0], g[1]), (1, 7), '... with subscripts as well';
    throws-like { g[2] }, X::AdHoc, message => 'a', '... which die later too';
}

sub dying { lazy gather { CATCH { default { take 7; die "again" } }; take 1; die "a" } }
is-deeply first-of(dying, 2), [1, 7], 'a handler that dies itself';
throws-like { first-of(dying, 3) }, X::AdHoc, message => 'again', '... with its own exception';

sub leaving { lazy gather { { LEAVE { take 7; die "b" }; take 1 }; take 3 } }
is-deeply first-of(leaving, 2), [1, 7], 'a LEAVE that takes and dies';
throws-like { first-of(leaving, 3) }, X::AdHoc, message => 'b', '... dies at the next pull';

sub warning { lazy gather { CONTROL { when CX::Warn { take 7; .resume } }; take 1; warn "w"; die "c" } }
is-deeply first-of(warning, 2), [1, 7], 'a CONTROL that resumes a body that dies';

{
    my @log;
    my \g = (lazy gather { CATCH { default { take 7; .resume } }; die "a"; @log.push: 'after'; take 2 }).cache;
    is-deeply first-of(g, 1), [7], 'the value taken before .resume comes first';
    is-deeply @log, [], '... and the resumed code has not run yet';
    is-deeply first-of(g, 2), [7, 2], '... it runs at the next pull';
    is-deeply @log, ['after'], '... once';
}

{
    my @log;
    my \g = lazy gather { CONTROL { when CX::Warn { take 7; .resume } }; warn "a"; @log.push: 'after'; take 2 };
    is-deeply first-of(g, 1), [7], 'a resumed warning';
    is-deeply @log, [], '... stops there as well';
}

{
    my $x = 1;
    sub collected-by-nobody { ENTER { Nil }; let $x = 9; take 5; 1 }
    try collected-by-nobody;
    is $x, 1, 'a take outside a gather undoes let beside a phaser';
    sub emitted-to-nobody { LEAVE { Nil }; let $x = 9; emit 5; 1 }
    try emitted-to-nobody;
    is $x, 1, '... and so does an emit outside a supply';
}

# What the body dies with after the pull is satisfied is not for the CATCH of
# the code that pulls, which sees it at the next pull.
{
    my @log;
    my $s = gather { take 1; CATCH { default { take 7; die 'n' } }; die 'a' };
    {
        @log.push: $s.head(2).List.raku;
        CATCH { default { @log.push: .message } }
    }
    is @log, ['(1, 7)'], 'a satisfied pull does not run the CATCH of its caller';
}
{
    my @log;
    my $s = gather { take 1; CATCH { default { take 7; die 'n' } }; die 'a' };
    {
        for $s<> { @log.push: $_ }
        CATCH { default { @log.push: .message } }
    }
    is @log, [1, 7, 'n'], '... a loop sees every value before the exception';
}
{
    my @log;
    my $s = gather { take 1; CATCH { default { take 7; take 8; die 'n' } }; die 'a' };
    {
        @log.push: $s[1];
        @log.push: $s[2];
        @log.push: $s[3];
        CATCH { default { @log.push: .message } }
    }
    is @log, [7, 8, 'n'], '... nor does an element that is there';
}
{
    my @log;
    my $s = gather { take 1; CONTROL { default { take 7; die 'n' } }; warn 'a' };
    {
        @log.push: $s.head(2).List.raku;
        CATCH { default { @log.push: .message } }
    }
    is @log, ['n'], 'a CONTROL that dies ends the pull';
}
{
    my @log;
    my $s = gather { take 1; CATCH { default { take 7; die 'n' } }; die 'a' };
    {
        @log.push: $s[1];
        CATCH { default { @log.push: 'first ' ~ .message } }
    }
    {
        {
            @log.push: $s[2];
            CATCH { default { @log.push: 'second ' ~ .message } }
        }
    }
    is @log, [7, 'second n'], 'the pull that asks for more runs its own CATCH';
}
