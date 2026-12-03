use Test;
use nqp;

# A given/with body that passes its read-only topic as a bare `$_` argument
# reads the topic from its own slot (ADR-19613, #20135): the argument is a
# value, so an `is rw` parameter still refuses it, and a sigilless one sees
# the value. Every answer is rakudo's; checked against it.

plan 9;

sub rw($t is rw) { $t = 7 }
sub sl(\t) { t.VAR.^name }
sub w(\t) { t = 6 }

# JSON::Fast's `jsonify` shape: type tests and calls on the `with` topic.
sub kind(\obj) {
    with obj {
        if nqp::istype($_, Int) { "int:" ~ sl($_) }
        elsif nqp::istype($_, Str) { "str:" ~ $_.chars }
        else { "other" }
    }
    else { "undef" }
}
is kind(5), 'int:Int', 'an Int topic passed to a sigilless parameter';
is kind("abc"), 'str:3', 'a Str topic';
is kind(Any), 'undef', 'an undefined topic takes the else branch';
is kind(1.5), 'other', 'the fallthrough branch';

throws-like { given 42 { rw($_) } }, X::Parameter::RW,
    'a read-only topic argument is refused by an is rw parameter';
throws-like { given 42 { w($_) } }, X::Assignment::RO,
    'a sigilless parameter cannot assign to a read-only topic';
throws-like { given "x" { rw(:t($_)) } }, Exception,
    'nor through a named argument';

my $x = 5;
given $x { rw($_) }
is $x, 7, 'a variable topic is still the variable';

my @r = do given 3 { nqp::istype($_, Int) ?? sl($_) !! "no" };
is-deeply @r, [ 'Int', ], 'do given with a topic argument';
