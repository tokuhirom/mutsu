use Test;

# A nested value-form `BEGIN` that ends with a variable of a scope around it
# runs at parse time and hands out that variable's static container, as
# rakudo hands out the static lexpad entry (ADR-20414, #20166). The scope's
# run-time variable is a fresh clone of it. Each expectation was checked
# against rakudo.

plan 8;

sub container-name { my $x = 5; (BEGIN { $x }).VAR.^name }
is container-name(), 'Scalar', 'the value is a Scalar container';

sub after-write { my $x; BEGIN { $x = 9 }; BEGIN { $x } }
is after-write(), 9, 'it holds what an earlier BEGIN of the scope stored';

sub static-state { my $n = 0; my $c = BEGIN { $n }; $c }
is static-state().raku, 'Any', 'it holds the static state, not the run-time initializer';

sub keeps-variable { my $x = 1; my $p = -> $y = BEGIN { $x } { $y }; $p(); $x }
is keeps-variable(), 1, 'the run-time variable is not rebound to the static container';

sub writes { my $x; my $p = -> $y = BEGIN { $x = 4; $x } { $y }; ($x, $p()) }
is-deeply writes(), (4, 4), 'a write it makes is the variable\'s static value';
is-deeply writes(), (4, 4), '... on every call';

sub typed { my Int $x; (BEGIN { $x }).raku }
is typed(), 'Int', 'a typed variable\'s container holds its type object';

sub arr { my @a; my $p = -> $y = BEGIN { @a.push(1); @a } { $y }; $p().elems }
is arr(), 1, 'an array variable hands out its static Array';
