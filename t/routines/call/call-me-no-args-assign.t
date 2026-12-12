use Test;

# `$obj() = v` with no call arguments calls the object's `CALL-ME` and
# assigns into what it returns, like `$obj(args) = v` (#21349).

plan 9;

class D { has $.v is rw; method CALL-ME() is rw { $!v } }

{
    my $d = D.new;
    $d() = 7;
    is $d.v, 7, '$obj() = v assigns through an is rw CALL-ME';
    $d() += 3;
    is $d.v, 10, '$obj() += v reads and writes through CALL-ME';
    $d.() = 11;
    is $d.v, 11, '$obj.() = v assigns through CALL-ME';
}

{
    my $box;
    my $p = class { method CALL-ME() is rw {
        Proxy.new(FETCH => -> $ { $box }, STORE => -> $, \v { $box = "stored {v}" })
    } }.new;
    $p() = 5;
    is $box, 'stored 5', 'a Proxy returned by CALL-ME receives the store';
}

{
    my $x = 1;
    my &r = sub () is rw { $x };
    r() = 4;
    is $x, 4, 'a zero-argument rw sub called by name still assigns through';
    &r() = 6;
    is $x, 6, 'a zero-argument rw sub called through its code variable assigns through';
    my $c = &r;
    $c() = 8;
    is $x, 8, 'a zero-argument rw sub held in a scalar assigns through';
}

{
    my $x = 2;
    my ($a, $b);
    ($a, $b) = 1, 2;
    is "$a $b", '1 2', 'a parenthesized list assignment is unaffected';
    throws-like { (1 + $x) = 3 }, X::Assignment::RO,
        'an expression value is still not a call';
}
