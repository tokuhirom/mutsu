use v6;
use Test;

# #24491: a placeholder in a method is refused with its text, not with the
# name of the exception's class.

plan 3;

my $source = 'class PlaceholderInMethod { method at { @_[0] } }';
my $proc = run $*EXECUTABLE, '-e', $source, :err, :out;
like $proc.err.slurp(:close), /'cannot be used in a method'/, 'the uncaught report';
try EVAL $source.subst('PlaceholderInMethod', 'PlaceholderInMethod2');
like $!.message, /'cannot be used in a method'/, 'the message under EVAL';
ok $! ~~ X::Comp, 'it is a compile-time error';
