use v6;
use nqp;
use Test;

# A user variable trait on a declaration inside an expression runs at run
# time, against the variable's own Scalar container, so a custom descriptor
# it binds (ADR-20492) hooks the stores through it (#21391).

plan 5;

my @log;

class Hook {
    has Mu $.d;
    method of { Int }
    method default { $!d.default }
    method dynamic { 0 }
    method name { 'hooked $v' }
    method next { self }
    method assigned(Mu $r is raw) is raw { @log.push: "assigned $r"; $r }
}

multi trait_mod:<is>(Variable $v, :$hooked!) {
    my Mu $var := $v.var;
    nqp::bindattr($var, Scalar, '$!descriptor',
        Hook.new(d => nqp::getattr($var, Scalar, '$!descriptor')));
}

sub set-rw($g is rw) { $g = 7 }(my $a is hooked);
is-deeply @log, ['assigned 7'], 'an is-rw parameter stores through the descriptor';
is nqp::getattr($a, Scalar, '$!descriptor').^name, 'Hook',
    'the variable holds the bound descriptor';
$a = 8;
is-deeply @log, ['assigned 7', 'assigned 8'], '...and its own later stores run it';

my $error;
sub set-str($g is rw) { $g = 'str' }
try { set-str(my $b is hooked); CATCH { default { $error = $_ } } }
ok $error ~~ X::TypeCheck::Assignment && $error.symbol eq 'hooked $v',
    'a store is type-checked against the descriptor';

@log = ();
my &c = { $a = 9 };
c();
is-deeply @log, ['assigned 9'], "a closure's store runs the descriptor";
