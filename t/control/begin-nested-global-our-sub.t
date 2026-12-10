use Test;

plan 4;

# A BEGIN nested in a routine that calls an `our sub` of a scope around it
# through `GLOBAL::` runs at parse time: the run installs the scope's sub,
# which rakudo puts in GLOBAL as the parse reaches it (#20166). None of the
# routines is ever called.

my ($plain, $args, $shadowed);

sub calls-global { our sub gh { 'g' }; BEGIN $plain = GLOBAL::gh() }
is $plain, 'g', 'a GLOBAL-qualified call of an our sub of the scope';

sub with-args { our sub gj($x, :$y) { "$x$y" }; BEGIN $args = GLOBAL::gj(1, :y(2)) }
is $args, '12', 'with positional and named arguments';

sub outer-our {
    our sub gs { 'outer' };
    sub inner-my { my sub gs { 'inner' }; BEGIN $shadowed = GLOBAL::gs() }
}
is $shadowed, 'outer', 'GLOBAL:: skips a nearer lexical sub of the name';

is GLOBAL::gh(), 'g', 'the our sub is in GLOBAL at run time';
