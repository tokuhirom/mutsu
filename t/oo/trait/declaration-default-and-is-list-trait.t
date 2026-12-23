use Test;

# rakudo 2026.11 is the reference (#23143).

plan 7;

# --- `our` with a default
{
    our $od is default(2);
    is $od, 2, 'an `our` variable starts at its default';
    $od = 5;
    is $od, 5, 'takes a value';
    $od = Nil;
    is $od, 2, 'and returns to the default';
    our Int $ot is default(7);
    is $ot, 7, 'a typed one';
    our $oi is default(3) = 4;
    is $oi, 4, 'an initializer wins';
}

# --- `is List` from an itemized Seq
{
    my @m is List = $((1, 2).Seq);
    is @m.elems, 2, 'an itemized Seq is iterated';
    my $s = (1, 2, 3).Seq;
    my @n is List = $s;
    is @n.elems, 3, 'and so is one in a scalar';
}
