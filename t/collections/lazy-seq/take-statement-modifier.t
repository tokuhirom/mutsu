use Test;

# `take` followed directly by a statement modifier is an argument-less
# `take` under that modifier (#20457).

plan 5;

my $died = 0;
{
    (gather { take for 1, 2, 3; }).eager;
    CATCH { default { $died++; is .message, "take without parameters doesn't make sense",
        'take for LIST compiles and dies as rakudo does' } }
}
is $died, 1, 'it died once';

is-deeply (gather { take while False; take 9 }).List, (9,), 'take while COND';
is-deeply (gather { take if False; take 5 }).List, (5,), 'take if COND';
is-deeply (gather { take $_ for 1, 2 }).List, (1, 2), 'take with an argument under for';
