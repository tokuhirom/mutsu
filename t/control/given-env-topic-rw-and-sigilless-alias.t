use Test;

# A given/with topic that the env holds (a body with a `try`, a closure...):
# a literal topic is a read-only value an `is rw` parameter refuses, and a
# `with` over a sigilless binding aliases the container it is bound to
# (#20155). Every answer is rakudo's; checked against it.

plan 10;

sub rw($t is rw) { $t = 7 }
sub r(\t) { t.VAR.^name }
sub w(\t) { t = 6 }

given 42 {
    my $res = (try { rw($_); 'wrote' }) // $!.^name;
    is $res, 'X::Parameter::RW', 'given over a literal: is rw refuses the topic in a try';
}

with 5 {
    my $res = (try { rw($_); 'wrote' }) // $!.^name;
    is $res, 'X::Parameter::RW', 'with over a literal: is rw refuses the topic in a try';
}

sub g(\obj) {
    with obj {
        my $kind = r($_);
        my $res = (try { w($_); 'wrote' }) // $!.^name;
        "$kind/$res"
    }
}
my $y = 1;
is g($y), 'Scalar/wrote', 'with over a sigilless parameter bound to a variable aliases it';
is $y, 6, '... and the write reaches the variable';
is g(3), 'Int/X::Assignment::RO', 'bound to a value, the topic is read-only';

my $z = 1;
given $z {
    my $res = (try { rw($_); 'wrote' }) // $!.^name;
    is $res, 'wrote', 'a variable topic still binds is rw';
}
is $z, 7, '... writing the variable';

sub h(\obj) { with obj { $_ = 9 } }
my $v = 1; h($v);
is $v, 9, 'assigning the topic of with over a sigilless parameter writes it';

# A nested routine's sigilless parameter relayed from a `$_` argument: the
# topic is the element, not some other frame's `$_`.
module M {
    our sub a(\obj) { my $r; sub j(\o) { with o { $r = "<$_>" } }; j(obj); $r }
    our sub b(\obj) { my $r; sub j(\o) { given o { $r = "<$_>" } }; j(obj); $r }
}
is <a b>.map({ M::a($_) }).join(','), '<a>,<b>', 'with over a relayed sigilless parameter';
is <a b>.map({ M::b($_) }).join(','), '<a>,<b>', 'given over a relayed sigilless parameter';
