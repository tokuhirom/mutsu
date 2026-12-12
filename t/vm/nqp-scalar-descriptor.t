use v6;
use nqp;
use Test;

# A custom `$!descriptor` bound onto a Scalar container hooks every store
# through it (ADR-20492): the descriptor's `default`, `of`, `name`,
# `assigned` and `next` run as rakudo's Scalar `store` calls them.

plan 10;

my @log;

class Hook {
    has Mu $.d;
    has $.typed = False;
    has $.next-standard = False;
    method of { $!typed ?? Int !! $!d.of }
    method default { 'dflt' }
    method dynamic { 0 }
    method name { 'hooked $x' }
    method next { $!next-standard ?? $!d !! self }
    method assigned(Mu $r is raw) is raw { @log.push: "assigned $r"; $r }
}

multi trait_mod:<is>(Variable $v, :$hooked!) {
    my Mu $var := $v.var;
    my %opts = $hooked ~~ Hash ?? $hooked.Hash !! ();
    nqp::bindattr($var, Scalar, '$!descriptor',
        Hook.new(d => nqp::getattr($var, Scalar, '$!descriptor'), |%opts));
}

{
    @log = ();
    my $w is hooked = 3;
    $w = 4;
    $w++;
    is-deeply @log, ['assigned 3', 'assigned 4', 'assigned 5'],
        'a trait-hooked variable runs the descriptor on every store';
    is $w, 5, '...and holds the stored value';
    is nqp::getattr($w, Scalar, '$!descriptor').^name, 'Hook',
        'getattr of $!descriptor answers the bound descriptor';
}

{
    my $w is hooked({ :typed }) = 1;
    my $error;
    try { $w = 'str'; CATCH { default { $error = $_ } } }
    ok $error ~~ X::TypeCheck::Assignment && $error.symbol eq 'hooked $x',
        'a store is type-checked against the descriptor of, naming its name';
    is $w, 1, '...and the failed store leaves the value';
}

{
    @log = ();
    my $w is hooked({ :next-standard }) = 1;
    $w = 2;
    is-deeply @log, ['assigned 1'],
        'next answering a standard descriptor clears the hook';
}

{
    @log = ();
    my $v;
    nqp::bindattr($v.VAR, Scalar, '$!descriptor',
        Hook.new(d => nqp::getattr($v.VAR, Scalar, '$!descriptor')));
    $v = 5;
    is-deeply @log, [], 'a descriptor bound at run time onto a plain lexical is not consulted';
}

{
    @log = ();
    sub f { my $z is hooked = 7; $z = 8; $z }
    f() for ^2;
    is-deeply @log, ['assigned 7', 'assigned 8', 'assigned 7', 'assigned 8'],
        'each entry of a routine clones the static descriptor';
}

{
    @log = ();
    for ^2 { my $q is hooked = 1; $q++ }
    is-deeply @log, ['assigned 1', 'assigned 2', 'assigned 1', 'assigned 2'],
        'each entry of a block clones the static descriptor';
}

{
    my Int $t = 1;
    my &keep = { $t };
    is nqp::getattr($t, Scalar, '$!descriptor').of.^name, 'Int',
        'a celled typed variable answers its of type';
}
