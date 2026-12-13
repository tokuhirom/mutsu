use Test;
use nqp;

# A custom container descriptor a user variable trait binds onto a `&`
# variable reaches the variable when it is declared in a block or a routine,
# as it does at the top level (#22061, Trait::Traced's `&` cases). Expected
# values are rakudo 2026.11's.

plan 5;

my @log;

my class Desc {
    has Mu $.d;
    method of      { $!d.of }
    method dynamic { $!d.dynamic }
    method default { $!d.default }
    method next    { self }
    method name    { 'logged' }
    method assigned(Mu $r is raw) is raw { @log.push: 'assigned'; $r }
}

multi sub trait_mod:<is>(Variable:D $v, :$logged!) {
    my Mu $var := $v.var;
    nqp::bindattr($var, Scalar, '$!descriptor',
        Desc.new(:d(nqp::getattr($var, Scalar, '$!descriptor'))));
}

{
    @log = ();
    my $r;
    { my &q is logged = { $_ * 2 }; $r = q(5) }
    is-deeply (@log, $r), (['assigned'], 10), 'a block-scoped & variable';
}

{
    @log = ();
    sub k2 { my &q is logged = { $_ }; q(2) }
    is k2(), 2, 'the routine still calls the code';
    is-deeply @log, ['assigned'], 'a routine-scoped & variable with an initializer';
}

{
    @log = ();
    sub k4 { my &q is logged; &q = { $_ }; q(4) }
    k4() for ^2;
    is-deeply @log, ['assigned', 'assigned'], 'each entry hooks its own container';
}

{
    @log = ();
    my &top is logged = { $_ };
    is-deeply @log, ['assigned'], 'a top-level & variable';
}
