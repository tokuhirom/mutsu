use v6;
use Test;

# ADR-18342 D5 / ADR-20166: a bare `BEGIN my @a = ...` or `BEGIN my %h = ...`
# declares the array or hash in the unit, holding what its initializer gave,
# and runs at parse time as `BEGIN my $x = ...` does. A later BEGIN, and the
# unit's run, see the same variable. Every expectation is what rakudo prints.

plan 8;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGINs: their output precedes it only if they ran
# at parse time.
for (
    'BEGIN my @log = 1, 2; BEGIN { say @log }; 1 +;', "[1 2]\n", 'an array',
    'BEGIN my %h = a => 1; BEGIN { say %h<a> }; 1 +;', "1\n", 'a hash',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what declared by a bare BEGIN: it runs at parse time";
}

BEGIN my @a = 1, 2;
BEGIN @a.push(3);
is @a.join(','), '1,2,3', 'a later BEGIN extends the declared array';
@a.push(4);
is @a.join(','), '1,2,3,4', 'and the unit keeps extending it';

BEGIN my %h = x => 1;
BEGIN %h<y> = 2;
is %h.keys.sort.join(','), 'x,y', 'a later BEGIN extends the declared hash';
is %h<x>, 1, 'with the initializer value';

BEGIN my @empty = ();
is @empty.elems, 0, 'an empty initializer';

my $seen = BEGIN @a.elems;
is $seen, 3, 'a value-form BEGIN reads the declared array';
