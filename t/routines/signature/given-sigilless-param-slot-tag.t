use Test;

# A sigilless parameter that is the topic of `with`/`given` (JSON::Fast's
# `jsonify(\obj) { with obj { ... } }`) has its topic source resolved through
# its slot, so the parameter needs no env mirror (#20411). The topic must
# still alias the caller's container, stay read-only for a value, and be
# readable by a run-time name.

plan 12;

sub set-through(\o) { with o { $_ = 42 } }
my $a = 1;
set-through($a);
is $a, 42, 'with over a sigilless container param writes through $_';

sub given-through(\o) { given o { $_ = 'g' } }
my $b = 'x';
given-through($b);
is $b, 'g', 'given over a sigilless container param writes through $_';

sub subst-through(\o) { given o { s/a/b/ } }
my $c = 'aaa';
subst-through($c);
is $c, 'baa', 's/// on the topic of a sigilless container param writes through';

sub try-write(\o) { with o { $_ = 5 } }
dies-ok { try-write(3) },
    'a sigilless param bound to a value is a read-only topic';

sub kind(\o) {
    with o {
        if $_ ~~ Int { 'Int' }
        elsif $_ ~~ Str { 'Str' }
        else { 'other' }
    }
    else { 'undefined' }
}
is kind(1), 'Int', 'value topic dispatches (Int)';
is kind('s'), 'Str', 'value topic dispatches (Str)';
is kind(Any), 'undefined', 'an undefined topic takes the else branch';

my @out;
sub walk(\o) {
    with o {
        if $_ ~~ Positional { walk($_) for .list }
        else { @out.push($_) }
    }
}
walk([1, [2, [3, 4]], 5]);
is @out.join(','), '1,2,3,4,5', 'recursive walk over a sigilless param topic';

sub by-name(\o) { with o { EVAL 'o' } }
is by-name(7), 7, 'the param is still readable by a run-time name';

sub inner-twice(\o) { with o { $_ = $_ + 1 }; with o { $_ = $_ * 10 } }
my $d = 1;
inner-twice($d);
is $d, 20, 'two topicalizers over the same param both write through';

sub pointy(\o) { with o -> $p { $p } }
is pointy(9), 9, 'a pointy with over a sigilless param binds its value';

sub read-after(\o) { with o { $_ = 'new' }; o }
my $e = 'old';
is read-after($e), 'new', 'the param reads the written value after the topicalizer';
