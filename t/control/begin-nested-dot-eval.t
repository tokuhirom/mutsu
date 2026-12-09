use Test;

plan 5;

# A BEGIN nested in a routine whose `.EVAL` is called on literal text runs at
# parse time like one calling `EVAL` on that text: the text names only
# routines of the scopes around it, which the run installs (#20166,
# ADR-20414 A2). The method form was refused as reflective before.

my ($routine, $multi, $read, $computed, $top);

sub calls-routine { sub helper { 'meth' }; BEGIN $routine = q[helper()].EVAL }
is $routine, 'meth', '.EVAL reaches a routine of the scope';

sub calls-multi { multi sub mh(Int) { 'i' }; multi sub mh(Str) { 's' }; BEGIN $multi = q[mh(1) ~ mh('a')].EVAL }
is $multi, 'is', '.EVAL reaches a multi family of the scope';

sub reads-var { my $x = 1; BEGIN $read = q[$x.raku].EVAL }
is $read, 'Any', '.EVAL reads the static state of a scope variable';

sub computed-text { sub ch { 'c' }; BEGIN $computed = ('c' ~ 'h()').EVAL }
is $computed, 'c', '.EVAL of computed text still reaches the scope';

BEGIN $top = q[6 * 7].EVAL;
is $top, 42, 'a top-level BEGIN runs .EVAL of literal text';
