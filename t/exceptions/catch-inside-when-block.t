use v6;
use Test;

# A `when` block is a block like any other: its CATCH and CONTROL handle what
# the block throws.

plan 14;

sub caught($x) { given $x { when 1 { CATCH { default { return 7 } }; die 5 }; default { 3 } } }
is caught(1), 7, 'the CATCH of a when block catches';
is caught(2), 3, 'and the other clause still runs';

sub said($x) {
    my @log;
    given $x {
        when 1 { @log.push: 'in'; CATCH { when X::AdHoc { @log.push: 'caught ' ~ .message } }; die 'x'; @log.push: 'no' }
        default { @log.push: 'default' }
    }
    @log.push: 'after';
    @log.join(',')
}
is said(1), 'in,caught x,after', 'the clause ends where it died, and no other clause runs';
is said(2), 'default,after', 'a clause that does not match has no part in it';

{
    my @log;
    for 1, 2 { when 1 { CATCH { default { @log.push: "c" } }; die 'x' }; @log.push: "d$_" }
    is @log.join(','), 'c,d2', 'in a for block the caught clause ends the iteration';
}
{
    my @log;
    for 1, 2 { when 1 { CATCH { default { @log.push: "c"; next } }; die 'x' }; @log.push: "d$_" }
    is @log.join(','), 'c,d2', 'and the CATCH can say next';
}
{
    my @log;
    given 1 { when 1 { CATCH { default { .resume } }; die 'x'; @log.push: 'r' } }
    is @log.join(','), 'r', 'the CATCH can resume';
}
{
    my @log;
    given 1 { when 1 { LEAVE @log.push: 'leave'; CATCH { default { @log.push: 'c' } }; die 'x' } }
    is @log.join(','), 'c,leave', 'a LEAVE beside it runs after it';
}
{
    my @log;
    given 1 { when 1 { CONTROL { when CX::Warn { @log.push: .message; .resume } }; warn 'w'; @log.push: 9 } }
    is @log.join(','), 'w,9', 'a CONTROL sees the warning';
}
{
    my @log;
    given 1 { when 1 { CATCH { default { } }; proceed }; default { @log.push: 'df' } }
    is @log.join(','), 'df', 'proceed leaves a block with a CATCH';
}
{
    my $r = do given 1 { when 1 { CATCH { default { } }; 5 } };
    is $r, 5, 'the block answers its last value';
}
{
    my $r = do given 1 { default { CATCH { default { } }; 5 } };
    is $r, 5, 'and so does a default block';
}
{
    my $r = do given 1 { when 1 { CATCH { default { } }; succeed 4 }; default { 6 } };
    is $r, 4, 'succeed with a value';
}
throws-like { given 1 { when Int { CATCH { when Str { } }; die 'zz' } } },
    X::AdHoc, 'what the CATCH does not handle goes on', message => 'zz';
