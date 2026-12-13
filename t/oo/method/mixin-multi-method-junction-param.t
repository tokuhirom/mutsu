use Test;

# A Junction argument binds whole to a `Junction` parameter of a multi
# method that a mixed-in role declares, also when the receiver is reached
# through a Proxy (#22005).

plan 6;

my $a = 7 but role :: {
    multi method w($v) { "any" }
    multi method w(Junction $v) { "junc" }
};
is $a.w(1|2), "junc", 'mixin multi with a Junction candidate takes it whole';
is $a.w(5), "any", 'a plain argument still picks the Any candidate';

my $b = Any but role :: {
    multi method w(Any: $v) { "any" }
    multi method w(Any: Junction $v) { "junc" }
};
is $b.w(1|2), "junc", 'type-object mixin with an Any: invocant marker';

my $c = 7 but role :: { method w($v) { "one:$v" } };
is-deeply $c.w(1|2).Str, any("one:1", "one:2").Str,
    'without a Junction candidate the call still autothreads';

my $p := Proxy.new(
    FETCH => method () { $a },
    STORE => method ($n) { });
is $p.w(1|2), "junc", 'Proxy receiver: the FETCHed value decides threading';
is $p.w(3), "any", 'Proxy receiver with a plain argument';
