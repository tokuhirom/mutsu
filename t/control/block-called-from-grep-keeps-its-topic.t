use Test;
use nqp;

# A block called with an argument from inside a `grep` callback binds that
# argument as its own `$_`. Storing `$_` into a container (`nqp::push`,
# `nqp::bindpos`) must not rebind it to the `grep` loop's element (#20044,
# which kept ParaSeq's resuming `:catch` from resuming). Checked against
# rakudo.

plan 6;

my $buf := nqp::create(IterationBuffer);
my @seen;

my &pushing = { nqp::push($buf, $_); @seen.push: $_ };
(^2).grep({ pushing("x"); True }).eager;
is-deeply @seen, ['x', 'x'], 'nqp::push keeps the block\'s own $_';
is nqp::elems($buf), 2, '... and pushed the argument';
is nqp::atpos($buf, 0), 'x', '... not the grep element';

@seen = ();
my &binding = { nqp::bindpos($buf, 0, $_); @seen.push: $_ };
(^1).grep({ binding("y"); True }).eager;
is-deeply @seen, ['y'], 'nqp::bindpos too';

# A writable `given` topic still hands its source's container on.
my $x = 1;
given $x { my %h = :$_; %h<_>++ }
is $x, 1, 'a hash built from a given topic copies its value';

@seen = ();
my &plain = { @seen.push: $_ };
(^2).grep({ plain("z"); True }).eager;
is-deeply @seen, ['z', 'z'], 'a block that only reads $_';
