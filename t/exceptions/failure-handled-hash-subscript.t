use Test;

# A key subscript with an already handled Failure key keys by its `.Str`
# instead of rethrowing. From Getopt::Subcommands' RUN-MAIN:
# `my $command = @*ARGS.shift; ... %commands{$command}` with no arguments.

plan 5;

my @empty;
my $c = @empty.shift;
my $p = $c ?? 'y' !! 'n';
is $p, 'n', 'the Failure is false (and now handled)';

my %h = x => 1;
lives-ok { my $x = %h{$c} }, 'a hash subscript with the handled Failure lives';
is-deeply %h{$c}, Any, 'and misses';
nok %h{$c}:exists, ':exists answers False';

my $d = @empty.shift;
throws-like { my $x = %h{$d} }, X::Cannot::Empty, 'an unhandled Failure key still throws';
