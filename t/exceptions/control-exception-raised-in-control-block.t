use v6;
use Test;

# An exception that a CONTROL block raises is not one of the block the CONTROL
# is in: the CATCH beside it does not take it, one around it or one nearer to
# the signal does (#24658).

plan 11;

{
    my $caught;
    {
        CATCH { default { $caught = "outer: {.message}" } }
        {
            CATCH { default { $caught = "beside: {.message}" } }
            CONTROL { default { die "x" } }
            warn "a";
        }
    }
    is $caught, 'outer: x', 'the CATCH beside the CONTROL does not take it';
}

{
    my $caught;
    {
        CATCH { default { $caught = "outer: {.message}" } }
        CONTROL { default { die "x" } }
        { CATCH { default { $caught = "inner: {.message}" } }; warn "a" }
    }
    is $caught, 'inner: x', 'a CATCH around the signal does';
}

{
    my ($inner, $after);
    {
        CONTROL { default { die "x" } }
        try { warn "a" };
        $inner = $!.message;
        $after = True;
    }
    is $inner, 'x', 'so does a try';
    ok $after, 'and the program goes on after it';
}

{
    my $beside = False;
    try {
        try {
            CATCH { default { $beside = True } }
            CONTROL { default { die "x" } }
            warn 1;
        }
    }
    nok $beside, 'the CATCH of a try does not take it either';
}

{
    my $w;
    {
        CONTROL { when CX::Warn { $w = $_; .resume } }
        warn "a";
    }
    isa-ok $w, CX::Warn, 'a warning can be kept';
}

try {
    CONTROL { default { .throw } }
    warn "a";
}
isa-ok $!, CX::Warn, '.throw of a warning in CONTROL raises it as an exception';

{
    my @seen;
    {
        CONTROL { default { try die "x"; @seen.push: 'resumed'; .resume } }
        warn 1;
        @seen.push: 'after';
    }
    is @seen, <resumed after>, 'a try within the handler still holds';
}

# `try` with `no fatal` hands a Failure on.
{
    my $r = try { no fatal; +"a" };
    isa-ok $r, Failure, 'try { no fatal; ... } answers the Failure';
    $r.so;
    my $on = False;
    try { no fatal; my $x = +"a"; $on = True; $x.so };
    ok $on, 'and goes on after it';
}

is-deeply (try { +"a" }), Nil, 'a plain try still throws it';
