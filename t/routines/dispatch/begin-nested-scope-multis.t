use Test;

plan 8;

# A BEGIN nested in a routine or a block calls a `multi` its scope (or a
# scope around it) declared ahead of it: the whole family the call
# dispatches over is installed for the BEGIN's run only, and stays lexical to
# its scope (#20166, ADR-20414). None of the enclosing routines is called.

my ($derived, $closed, $closes, $recursive, $core, $proto-body);

sub derives {
    multi sub h(Int) { 'i' }
    { multi sub h(Str) { 's' }; BEGIN $derived = h(1) ~ h('a') }
}
is $derived, 'is', "a scope's candidates join those of the scope around it";

sub proto-closes {
    multi sub h(Int) { 'i' }
    { proto sub h($) {*}; multi sub h(Str) { 's' }; BEGIN $closed = (try h('1'.Int)) // 'none' }
}
is $closed, 'none', 'a proto of the inner scope closes its family';

sub reads-scope-var {
    my $k = 5;
    multi sub h(Int $n) { $n ~ ($k // 'U') }
    BEGIN $closes = h(1);
}
is $closes, '1U', 'a candidate sees the static state of the scope';

sub recurses {
    multi sub fam-only(Int $n) { $n > 0 ?? fam-only($n - 1) ~ 'x' !! 'z' }
    BEGIN $recursive = fam-only(2);
}
is $recursive, 'zxx', 'a candidate that calls its own family';

sub with-proto-body {
    proto sub wrapped($) { '<' ~ {*} ~ '>' }
    multi sub wrapped(Int) { 'i' }
    multi sub wrapped(Str) { 's' }
    BEGIN $proto-body = wrapped(1) ~ wrapped('a');
}
is $proto-body, '<i><s>', 'a proto with a body around its candidates';

sub core-candidate {
    multi sub abs(Str $s) { 'str' }
    BEGIN $core = abs('x') ~ abs(-2);
}
is $core, 'str2', 'a candidate joining a core routine still sees the core candidates';

nok (try &::('fam-only')).defined, 'the family is not left installed outside its scope';
is abs(-3), 3, 'the core routine is untouched';
