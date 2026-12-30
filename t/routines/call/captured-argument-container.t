use Test;

# `\($v)[0]` is the container of `$v`: what reads the subscript for a container
# gets that one.

plan 4;

sub set($q is rw) { $q = 7 }

subtest 'a positional argument' => {
    my $v = 1;
    my $c = \($v, 2);
    set($c[0]);
    is $v, 7, 'as an rw argument';
    given $c[0] { $_ = 8 }
    is $v, 8, 'as the topic of given';
    { temp $c[0] = 9; is $v, 9, 'temp writes it' }
    is $v, 8, 'and restores it';
    throws-like { set($c[1]) }, X::Parameter::RW, 'a bare value has no container';
}

subtest 'a named argument' => {
    my $v = 1;
    my $c = \(:$v);
    set($c<v>);
    is $v, 7, 'as an rw argument';
    given $c<v> { $_ = 8 }
    is $v, 8, 'as the topic of given';
}

subtest 'a capture parameter' => {
    sub f(|c) { set(c[0]) }
    my $v = 1;
    f($v);
    is $v, 7, 'hands on its argument';
}

subtest 'a Proxy whose FETCH answers a missing element' => {
    my %h;
    my $p := Proxy.new(FETCH => { %h<z> }, STORE => -> $, $n { %h<z> = $n });
    is $p--, 0, 'steps from nothing';
    $p++;
    ++$p;
    is-deeply %h, %(z => 1), 'and stores the result';
}
